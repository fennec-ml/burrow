type query = { fields : Fields.t; search : Search.t; prefix : string; document : string -> Bson.t option }
type found = { id : string; score : float }

(* ---- what is asked of the index --------------------------------------------------------------------------------- *)

(* A phrase, folded if that is the same for all documents and nothing but letters counts, and its bit in what a document shows. *)
type phrase = { folded : string option; bit : int }

type t = {
  table : Table.t;
  query : query;
  scored : bool;
  shelf : Shelf.t;
  languages : Language.t list;
  phrases : phrase list;
  not_phrases : phrase list;
  told : bool;  (* whether the index knows of every excluded term where it is, and case and diacritics do not count *)
  mutable checked : int;  (* documents that were read to be sure *)
}

let start table query ~scored =
  let shelf = Shelf.read table and search = query.search in
  let languages = List.filter_map Language.of_name (Shelf.languages shelf) in
  let turkish = List.filter (fun (l : Language.t) -> l.turkish) languages in
  let folded (phrase : Search.phrase) =
    if search.exact <> None then None
    else if turkish = [] || phrase.folded = phrase.turkish then Some phrase.folded
    else if List.compare_lengths turkish languages = 0 then Some phrase.turkish
    else None
  in
  (* there are 62 bits, and no document shows a phrase without one *)
  let phrase behind at phrase = { folded = folded phrase; bit = (if behind + at < 62 then 1 lsl (behind + at) else 0) } in
  (* a word that one language leaves out, and the index with it, may be excluded in another *)
  let leaves_out (l : Language.t) =
    l.name <> search.language.name && Array.exists (fun word -> List.mem (Language.stem l word) search.not_terms) l.stop_words
  in
  { table;
    query;
    scored;
    shelf;
    languages;
    phrases = List.mapi (phrase 0) search.phrases;
    not_phrases = List.mapi (phrase (List.length search.phrases)) search.not_phrases;
    told = search.exact = None && (search.not_terms = [] || not (List.exists leaves_out languages));
    checked = 0 }

(* So many documents are read before all the words of the index are. *)
let enough = 256

(* ---- one part ----------------------------------------------------------------------------------------------------------- *)

type part = {
  terms : (Postings.reader * int) list list;  (* for each term, the documents of each form, and what this shows *)
  not_terms : Postings.reader list;
  evidence : (Evidence.t list * Evidence.t list) Lazy.t;  (* of the phrases, and of the excluded ones *)
}

let open_part t segment =
  let { search; prefix; _ } = t.query in
  let postings = Segment.postings t.table segment in
  let forms term = Segment.starting t.table segment (prefix ^ Term.of_stem term) in
  let before = String.length prefix in
  let shown (entry : Segment.entry) =
    let form = Term.form (String.sub entry.word before (String.length entry.word - before)) in
    let add shown { folded; bit } = match folded with Some phrase when Evidence.shows ~form phrase -> shown lor bit | _ -> shown in
    List.fold_left add 0 (t.phrases @ t.not_phrases)
  in
  let evidence () =
    let all = Evidence.read t.table segment ~prefix ~languages:t.languages (List.map (fun p -> p.folded) (t.phrases @ t.not_phrases)) in
    let phrases = List.length t.phrases in
    (List.filteri (fun at _ -> at < phrases) all, List.filteri (fun at _ -> at >= phrases) all)
  in
  { terms = List.map (fun term -> List.map (fun entry -> (postings entry, shown entry)) (forms term)) search.terms;
    not_terms = List.concat_map (fun term -> List.map postings (forms term)) (if search.exact = None then search.not_terms else []);
    evidence = lazy (evidence ()) }

(* ---- 256 documents at a time ------------------------------------------------------------------------------------------------ *)

let at_once = Documents.at_once

type window = {
  scores : float array;  (* below zero for one without any of the terms *)
  shown : int array;
  places : Postings.places array;
  strings : Score.string_ array array;
}

let window () =
  { scores = Array.make at_once 0.; shown = Array.make at_once 0; places = Array.make at_once []; strings = Array.make at_once [||] }

let each_until next f reader =
  while Postings.document reader < next do
    f (Postings.document reader);
    Postings.next reader
  done

(* Several forms of a term may be in one document, and what it adds to the score depends on all of them. *)
let add_term t w documents forms =
  let first = Documents.first documents in
  let touched = ref [] in
  let add_places slot (places : Postings.places) =
    let strings = w.strings.(slot) in
    if strings <> [||] then begin
      if w.places.(slot) = [] then touched := slot :: !touched;
      w.places.(slot) <- Postings.join w.places.(slot) (if places = [] then [ (Score.longest strings, 1) ] else places)
    end
  in
  let read (reader, shown) =
    let see number =
      let slot = number - first in
      w.shown.(slot) <- w.shown.(slot) lor shown;
      if t.scored then begin
        if w.strings.(slot) = [||] then w.strings.(slot) <- Documents.strings documents number;
        add_places slot (Postings.places reader)
      end
      else if Documents.is_there documents number then w.scores.(slot) <- 0.
    in
    each_until (first + at_once) see reader
  in
  List.iter read forms;
  let score slot =
    w.scores.(slot) <- Float.max 0. w.scores.(slot) +. Score.of_places t.query.fields.counts w.strings.(slot) w.places.(slot);
    w.places.(slot) <- []
  in
  List.iter score !touched

(* One that has a term. If the index is not [sure] it may still lack a phrase, or have an excluded one. *)
type candidate = { number : int; score : float; sure : bool }

let judge t part ~shown number score =
  let shows { bit; _ } = shown land bit <> 0 in
  let answer phrase evidence = if shows phrase then Evidence.Yes else Evidence.ask evidence number in
  let phrases, not_phrases =
    if List.for_all shows t.phrases && t.not_phrases = [] then ([], [])
    else if t.checked < enough then (List.map (fun p -> if shows p then Evidence.Yes else Unsure) t.phrases, List.map (fun p -> if shows p then Evidence.Yes else Unsure) t.not_phrases)
    else
      let phrases, not_phrases = Lazy.force part.evidence in
      (List.map2 answer t.phrases phrases, List.map2 answer t.not_phrases not_phrases)
  in
  if List.mem Evidence.No phrases || List.mem Evidence.Yes not_phrases then None
  else Some { number; score; sure = t.told && List.for_all (( = ) Evidence.Yes) phrases && List.for_all (( = ) Evidence.No) not_phrases }

(* the candidates around the next document that has a term *)
let next_window t part w =
  let next = List.fold_left (List.fold_left (fun next (reader, _) -> Int.min next (Postings.document reader))) max_int part.terms in
  if next = max_int then None
  else begin
    let documents = Documents.around t.table next in
    let first = Documents.first documents in
    Array.fill w.scores 0 at_once (-1.);
    Array.fill w.shown 0 at_once 0;
    Array.fill w.strings 0 at_once [||];
    List.iter (add_term t w documents) part.terms;
    List.iter (each_until (first + at_once) (fun number -> if number >= first then w.scores.(number - first) <- -1.)) part.not_terms;
    let candidate slot = if w.scores.(slot) < 0. then None else judge t part ~shown:w.shown.(slot) (first + slot) w.scores.(slot) in
    Some (List.filter_map candidate (List.init at_once Fun.id))
  end

let candidates t =
  let w = window () in
  let of_part segment =
    let part = open_part t segment in
    Seq.concat_map List.to_seq (Seq.of_dispenser (fun () -> next_window t part w))
  in
  Seq.concat_map of_part (List.to_seq (Shelf.parts t.shelf))

(* ---- the answers ----------------------------------------------------------------------------------------------------------------- *)

let found t =
  let documents = ref (Documents.around t.table 0) in
  fun { number; score; sure } ->
    if number / at_once <> Documents.first !documents / at_once then documents := Documents.around t.table number;
    let id = Option.get (Documents.id !documents number) in
    let holds () =
      t.checked <- t.checked + 1;
      match t.query.document id with Some doc -> One.holds t.query.fields t.query.search doc | None -> false
    in
    if sure || holds () then Some { id; score } else None

let all table query ~scored =
  let t = start table query ~scored in
  Seq.filter_map (found t) (candidates t)

let best table query =
  let t = start table query ~scored:true in
  let better a b = match Float.compare b.score a.score with 0 -> Int.compare a.number b.number | order -> order in
  Seq.filter_map (found t) (fun () -> Ranking.in_order better (Array.of_seq (candidates t)) ())

let count table query = Seq.length (all table query ~scored:false)
