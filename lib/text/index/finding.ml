open Query.Text_index

type query = { fields : Fields.t; search : Search.t; prefix : string; every : bool }

(* ---- what is asked of the index --------------------------------------------------------------------------------- *)

(* A phrase, folded if that is the same for all documents and nothing but letters counts, and its bit in what a document shows. *)
type phrase = { folded : string option; bit : int }

(* What was found out on the way about the documents of a part, which never changes. *)
type learned = {
  names : string list;  (* the languages there were *)
  evidence : (int, Evidence.t list) Hashtbl.t;  (* by the number of the part, of the phrases and then of the excluded ones *)
  mutable checked : int;  (* documents that were read to be sure *)
}

type t = {
  lookup : lookup;
  query : query;
  scored : bool;
  shelf : Shelf.t;
  languages : Language.t list;
  phrases : phrase list;
  not_phrases : phrase list;
  told : bool;  (* whether the index knows of every excluded term where it is, and case and diacritics do not count *)
  learned : learned;
  mutable around : Documents.t;  (* the last document that was asked for *)
}

let start ?before lookup query ~scored =
  let shelf = Shelf.read lookup.table and search = query.search in
  let names = Shelf.languages shelf in
  let languages = List.filter_map Language.of_name names in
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
  let learned =
    match before with
    | Some { learned; _ } when learned.names = names -> learned
    | _ -> { names; evidence = Hashtbl.create 8; checked = 0 }
  in
  { lookup;
    query;
    scored;
    shelf;
    languages;
    phrases = List.mapi (phrase 0) search.phrases;
    not_phrases = List.mapi (phrase (List.length search.phrases)) search.not_phrases;
    told = search.exact = None && (search.not_terms = [] || not (List.exists leaves_out languages));
    learned;
    around = Documents.around lookup.table 0 }

let around t number =
  if number / Documents.at_once <> Documents.first t.around / Documents.at_once then t.around <- Documents.around t.lookup.table number;
  t.around

(* ---- one part ----------------------------------------------------------------------------------------------------------- *)

type part = {
  terms : (Postings.reader * int) list list;  (* for each term, the documents of each form, and what this shows *)
  not_terms : Postings.reader list;
}

let open_part t segment =
  let { search; prefix; _ } = t.query in
  let postings = Segment.postings t.lookup.table segment in
  let forms term = Segment.starting t.lookup.table segment (prefix ^ Term.of_stem term) in
  let before = String.length prefix in
  let shown (entry : Segment.entry) =
    let form = Term.form (String.sub entry.word before (String.length entry.word - before)) in
    let add shown { folded; bit } = match folded with Some phrase when Evidence.shows ~form phrase -> shown lor bit | _ -> shown in
    List.fold_left add 0 (t.phrases @ t.not_phrases)
  in
  { terms = List.map (fun term -> List.map (fun entry -> (postings entry, shown entry)) (forms term)) search.terms;
    not_terms = List.concat_map (fun term -> List.map postings (forms term)) (if search.exact = None then search.not_terms else []) }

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

(* of the word that is [at] this place among those that are looked for *)
let each_until lookup ~at next f reader =
  while Postings.document reader < next do
    lookup.passed.(at) <- lookup.passed.(at) + 1;
    f (Postings.document reader);
    Postings.next reader
  done

(* Several forms of a term may be in one document, and what it adds to the score depends on all of them. *)
let add_term t w documents at forms =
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
    each_until t.lookup ~at (first + at_once) see reader
  in
  List.iter read forms;
  let score slot =
    w.scores.(slot) <- Float.max 0. w.scores.(slot) +. Score.of_places t.query.fields.counts w.strings.(slot) w.places.(slot);
    w.places.(slot) <- []
  in
  List.iter score !touched

(* One that has a term. *)
type candidate = { number : int; score : float; shown : int }

let shows shown { bit; _ } = shown land bit <> 0

(* the candidates around the next document that has a term *)
let next_window t part w =
  let next = List.fold_left (List.fold_left (fun next (reader, _) -> Int.min next (Postings.document reader))) max_int part.terms in
  if next = max_int then None
  else begin
    let documents = Documents.around t.lookup.table next in
    let first = Documents.first documents in
    Array.fill w.scores 0 at_once (-1.);
    Array.fill w.shown 0 at_once 0;
    Array.fill w.strings 0 at_once [||];
    List.iteri (add_term t w documents) part.terms;
    let exclude number = if number >= first then w.scores.(number - first) <- -1. in
    List.iter (each_until t.lookup ~at:(List.length part.terms) (first + at_once) exclude) part.not_terms;
    let candidate slot =
      let score = w.scores.(slot) and shown = w.shown.(slot) in
      if score < 0. || List.exists (shows shown) t.not_phrases then None else Some { number = first + slot; score; shown }
    in
    Some (List.filter_map candidate (List.init at_once Fun.id))
  end

(* those after a number that have one of the terms *)
let with_terms ~after t =
  let w = window () in
  let of_part (segment : Segment.t) =
    let part = open_part t segment in
    let begins = (after + 1) / at_once * at_once in
    let skip reader = while Postings.document reader < begins do Postings.next reader done in
    List.iter (List.iter (fun (reader, _) -> skip reader)) part.terms;
    Seq.concat_map List.to_seq (Seq.of_dispenser (fun () -> next_window t part w))
  in
  let parts = List.filter (fun (segment : Segment.t) -> segment.next > after + 1) (Shelf.parts t.shelf) in
  Seq.drop_while (fun { number; _ } -> number <= after) (Seq.concat_map of_part (List.to_seq parts))

(* or all that are there *)
let every ~after t =
  let one number =
    if not (Documents.is_there (around t number) number) then None
    else begin
      t.lookup.passed.(0) <- t.lookup.passed.(0) + 1;
      Some { number; score = 0.; shown = 0 }
    end
  in
  Seq.filter_map one (Seq.take (Shelf.next t.shelf - after - 1) (Seq.ints (after + 1)))

let candidates ~after t = if t.query.every then every ~after t else with_terms ~after t

(* ---- which of them it is about ---------------------------------------------------------------------------------------------- *)

(* So many documents are read before all the words of the index are. *)
let enough = 256

let evidence t number =
  let part = List.find (fun (part : Segment.t) -> number < part.next) (Shelf.parts t.shelf) in
  match Hashtbl.find_opt t.learned.evidence part.id with
  | Some evidence -> evidence
  | None ->
      let phrases = List.map (fun phrase -> phrase.folded) (t.phrases @ t.not_phrases) in
      let evidence = Evidence.read t.lookup.table part ~prefix:t.query.prefix ~languages:t.languages phrases in
      Hashtbl.replace t.learned.evidence part.id evidence;
      evidence

(* what the index itself says of the phrases *)
let told t { number; shown; _ } =
  if List.for_all (shows shown) t.phrases && t.not_phrases = [] then Evidence.Yes
  else if t.learned.checked < enough then Unsure
  else begin
    let answer phrase evidence = if shows shown phrase then Evidence.Yes else Evidence.ask evidence number in
    let turned : Evidence.answer -> Evidence.answer = function Yes -> No | No -> Yes | Unsure -> Unsure in
    let answers = List.map2 answer (t.phrases @ t.not_phrases) (evidence t number) in
    let phrases = List.length t.phrases in
    let answers = List.mapi (fun at answer -> if at < phrases then answer else turned answer) answers in
    if List.mem Evidence.No answers then No else if List.mem Evidence.Unsure answers then Unsure else Yes
  end

let holds t id =
  t.learned.checked <- t.learned.checked + 1;
  match t.lookup.document id with Some doc -> One.holds t.query.fields t.query.search doc | None -> false

(* one that has gone since it was a candidate has none *)
let id t number = Documents.id (around t number) number

let is_one t candidate =
  match told t candidate with
  | No -> false
  | Yes when t.told -> true
  | Yes | Unsure -> Option.fold ~none:false ~some:(holds t) (id t candidate.number)

let found t ({ number; score; _ } as candidate) =
  if is_one t candidate then Option.map (fun id -> { id; number; score }) (id t number) else None

(* ---- the answers ----------------------------------------------------------------------------------------------------------------- *)

let count query lookup =
  let t = start lookup query ~scored:false in
  Seq.fold_left (fun n candidate -> if is_one t candidate then n + 1 else n) 0 (candidates t ~after:(-1))

(* [again] says how it goes on with another lookup, behind the number of the last candidate. *)
let rec reading t coming ~again ~after =
  let next lookup =
    let here = lookup == t.lookup in
    let t = if here then t else start ~before:t lookup t.query ~scored:t.scored in
    let rec go coming =
      match coming () with
      | Seq.Nil -> None
      | Cons (candidate, rest) -> (
          match found t candidate with Some found -> Some (found, reading t rest ~again ~after:candidate.number) | None -> go rest)
    in
    go (if here then coming else again t coming ~after)
  in
  { next }

let first query ~scored coming ~again =
  let next lookup =
    let t = start lookup query ~scored in
    (reading t (coming t) ~again:(again t) ~after:(-1)).next lookup
  in
  { next }

(* What comes meanwhile has a number from the next one on. *)
let all query ~scored =
  let before { shelf; _ } candidates = Seq.take_while (fun { number; _ } -> number < Shelf.next shelf) candidates in
  first query ~scored (candidates ~after:(-1)) ~again:(fun first t _ ~after -> before first (candidates t ~after))

let best query =
  let better a b = match Float.compare b.score a.score with 0 -> Int.compare a.number b.number | order -> order in
  let in_order t = Seq.memoize (Ranking.in_order better (Array.of_seq (candidates t ~after:(-1)))) in
  first query ~scored:true in_order ~again:(fun _ _ coming ~after:_ -> coming)
