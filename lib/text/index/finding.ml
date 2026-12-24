open Query.Text_index

type query = { fields : Fields.t; search : Search.t; prefix : string; every : bool }

(* ---- what is asked of the index --------------------------------------------------------------------------------- *)

(* What the words of the index can tell of a phrase: what it needs of them, what a form says that has all of it inside, and what forms say that do something of
   what it needs. *)
type phrase = { needs : Evidence.needs option; shown : int; said : (Evidence.need * int) list }

type t = {
  lookup : lookup;
  query : query;
  scored : bool;
  shelf : Shelf.t;
  languages : Language.t list;
  phrases : phrase list;
  not_phrases : phrase list;
  terms : (string * int) list;  (* and what the forms of each say *)
  in_phrases : int;  (* what those say that are in a phrase *)
  told : bool;  (* whether the index knows of every excluded term where it is, and case and diacritics do not count *)
  names : string list;  (* the languages there were *)
  evidence : (int, Evidence.t) Hashtbl.t;  (* about each part, by its number, if documents in it were read in vain: a part never changes *)
  documents : int -> Documents.t;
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
  let bits = ref 0 in
  let bit () = incr bits; Window.bit (!bits - 1) in
  (* of very many phrases the last ones are looked for in the documents only *)
  let phrase ~is_wanted phrase =
    let needs = if !bits < Window.bits then Option.map Evidence.needs (folded phrase) else None in
    let shown = match needs with Some { is_one_word = true; _ } -> bit () | _ -> 0 in
    { needs; shown; said = (match needs with Some { each; _ } when is_wanted -> List.map (fun need -> (need, bit ())) each | _ -> []) }
  in
  let phrases = List.map (phrase ~is_wanted:true) search.phrases in
  let not_phrases = List.map (phrase ~is_wanted:false) search.not_phrases in
  let terms = List.map (fun term -> (term, bit ())) (Term.Set.elements search.terms) in
  let is_in_phrase (term, bit) = bit <> 0 && List.exists (fun (phrase : Search.phrase) -> Term.Set.mem term phrase.terms) search.phrases in
  (* a word that one language leaves out, and the index with it, may be excluded in another *)
  let leaves_out (l : Language.t) =
    l.name <> search.language.name && Array.exists (fun word -> Term.Set.mem (Language.stem l word) search.not_terms) l.stop_words
  in
  { lookup;
    query;
    scored;
    shelf;
    languages;
    phrases;
    not_phrases;
    terms;
    in_phrases = List.fold_left (fun all term -> if is_in_phrase term then all lor snd term else all) 0 terms;
    told = search.exact = None && (Term.Set.is_empty search.not_terms || not (List.exists leaves_out languages));
    names;
    evidence = (match before with Some { evidence; names = same; _ } when same = names -> evidence | _ -> Hashtbl.create 8);
    documents = Documents.near lookup.table }

(* ---- those that have a term, 64 at a time ------------------------------------------------------------------------- *)

let at_once = Documents.at_once

(* The next candidates, and the number from which on it goes on behind them. *)
type window = { candidates : Window.candidate list; next : int }

(* The forms of each term, and those of the excluded ones, from a document on. Most likely those documents have the phrases that have all their words, and in
   the same form if there are any with that. *)
let open_part t segment ~from =
  let { search; prefix; _ } = t.query in
  let postings = Segment.postings t.lookup.table segment in
  let phrases = List.filter (fun phrase -> phrase.shown <> 0) (t.phrases @ t.not_phrases) in
  let needs = List.filter (fun (_, bit) -> bit <> 0) (List.concat_map (fun phrase -> phrase.said) t.phrases) in
  let form ~at says (entry : Segment.entry) =
    let form = Term.form ~from:(String.length prefix) entry.word in
    let show says { needs; shown; _ } = match needs with Some needs when Evidence.shows form needs -> says lor shown | _ -> says in
    let meet says (need, bit) = if Evidence.meets form need then says lor bit else says in
    let postings = postings entry in
    ignore (Postings.skip postings from);
    { Window.postings; at; says = List.fold_left meet (List.fold_left show says phrases) needs; documents = entry.documents }
  in
  let forms ~at says term =
    Query.Pace.now ();
    List.map (form ~at says) (Segment.starting t.lookup.table segment (prefix ^ Term.of_stem term))
  in
  let terms = List.mapi (fun at (term, bit) -> forms ~at (Window.met lor bit) term) t.terms in
  let not_terms = if search.exact = None then Term.Set.elements search.not_terms else [] in
  let excluded = List.concat_map (forms ~at:(List.length terms) Window.excluded) not_terms in
  let can = List.fold_left (List.fold_left (fun can (word : Window.word) -> can lor word.says)) 0 terms in
  (terms, excluded, List.fold_left (fun likely (_, bit) -> likely lor (can land bit)) t.in_phrases needs)

let read_part t room (segment : Segment.t) (terms, excluded, likely) =
  let weights = if t.scored then Some t.query.fields.counts else None in
  let window () =
    Query.Pace.now ();
    let next = List.fold_left (List.fold_left (fun next (word : Window.word) -> Int.min next (Postings.document word.postings))) max_int terms in
    if next = max_int then None
    else begin
      let first = next / at_once * at_once in
      let candidates =
        Window.read room (lazy (t.documents first)) ~first ~weights ~removed:(segment.removed > 0) ~passed:t.lookup.passed ~likely (terms @ [ excluded ])
      in
      Some { candidates; next = Int.min (first + at_once) segment.next }
    end
  in
  Seq.of_dispenser window

(* or all documents that are there *)
let every t ~from =
  let window documents =
    let first = Documents.first documents in
    let add found number =
      if number < from || not (Documents.is_there documents number) then found else { Window.number; score = 0.; said = Window.met; is_likely = true } :: found
    in
    let candidates = List.fold_left add [] (List.init at_once (fun at -> first + at_once - 1 - at)) in
    t.lookup.passed.(0) <- t.lookup.passed.(0) + List.length candidates;
    { candidates; next = first + at_once }
  in
  Seq.map window (Documents.all t.lookup.table ~from)

let windows t ~from =
  if t.query.every then every t ~from
  else
    let parts = List.filter (fun (segment : Segment.t) -> segment.next > from) (Shelf.parts t.shelf) in
    let room = Window.make () in
    Seq.concat_map (fun part -> read_part t room part (open_part t part ~from)) (List.to_seq parts)

(* ---- which of them it is about ---------------------------------------------------------------------------------------------- *)

let is_shown said { shown; _ } = said land shown <> 0

(* what the index itself says of the phrases *)
let answer t { Window.number; said; _ } evidence =
  if t.not_phrases = [] && List.for_all (is_shown said) t.phrases then Evidence.Yes
  else
    match evidence with
    | None -> Unsure
    | Some evidence ->
      let answer phrase answer = if is_shown said phrase then Evidence.Yes else answer in
      let turned : Evidence.answer -> Evidence.answer = function Yes -> No | No -> Yes | Unsure -> Unsure in
      let phrases = List.length t.phrases in
      let answers = List.map2 answer (t.phrases @ t.not_phrases) (Evidence.ask evidence number) in
      let answers = List.mapi (fun at answer -> if at < phrases then answer else turned answer) answers in
      if List.mem Evidence.No answers then No else if List.mem Evidence.Unsure answers then Unsure else Yes

(* Of one that has all the words the others say nothing. *)
let read_in_vain t (part : Segment.t) evidence =
  let prefix = t.query.prefix in
  let evidence =
    match evidence with
    | Some evidence -> evidence
    | None ->
      let phrases = List.map (fun phrase -> phrase.needs) (t.phrases @ t.not_phrases) in
      let evidence = Evidence.start t.lookup.table part ~prefix ~languages:t.languages phrases in
      Hashtbl.add t.evidence part.id evidence;
      evidence
  in
  Evidence.go_on t.lookup.table part ~prefix evidence

let has_phrases t (candidate : Window.candidate) id =
  let part = Shelf.part_of t.shelf candidate.number in
  let evidence = Hashtbl.find_opt t.evidence part.id in
  match answer t candidate evidence with
  | No -> false
  | Yes when t.told -> true
  | Yes | Unsure ->
    let holds = match t.lookup.document id with Some doc -> One.holds t.query.fields t.query.search doc | None -> false in
    if not (holds || candidate.is_likely) then read_in_vain t part evidence;
    holds

(* whether a term is all that is asked for *)
let is_simple t = t.told && t.phrases = [] && t.not_phrases = []

(* one that has gone since it was a candidate has no id *)
let found t ({ number; score; _ } as candidate : Window.candidate) =
  match Documents.id (t.documents number) number with
  | Some id when is_simple t || has_phrases t candidate id -> Some { id; number; score }
  | _ -> None

(* ---- one after the other ------------------------------------------------------------------------------------------------------- *)

(* Candidates that are known, and how it goes on with the lookup of that time. What comes meanwhile has a number from [until] on. *)
type coming = { known : Window.candidate list; more : t -> coming option }

let rec reading t { known; more } =
  let next lookup =
    let t = if lookup == t.lookup then t else start ~before:t lookup t.query ~scored:t.scored in
    let rec go known more =
      match known with
      | candidate :: known -> ( match found t candidate with Some found -> Some (found, reading t { known; more }) | None -> go known more)
      | [] -> Option.bind (more t) (fun { known; more } -> go known more)
    in
    go known more
  in
  { next }

let first query ~scored coming =
  let next lookup =
    let t = start lookup query ~scored in
    (reading t (coming t)).next lookup
  in
  { next }

(* First those that are likely, and then the others, if there are any. *)
let all query ~scored =
  let coming start =
    let until = Shelf.next start.shelf and others = ref false in
    let rec pass ~likely t windows_of_t ~from now =
      match (if now == t then windows_of_t else windows now ~from) () with
      | Seq.Cons (window, rest) ->
        let mine, not_mine = List.partition (fun (candidate : Window.candidate) -> candidate.is_likely = likely) window.candidates in
        if not_mine <> [] then others := true;
        Some { known = List.filter (fun (candidate : Window.candidate) -> candidate.number < until) mine; more = pass ~likely now rest ~from:window.next }
      | Nil -> if likely && !others then pass ~likely:false now (windows now ~from:0) ~from:0 now else None
    in
    { known = []; more = pass ~likely:true start (windows start ~from:0) ~from:0 }
  in
  first query ~scored coming

let better (a : Window.candidate) (b : Window.candidate) =
  match Float.compare b.score a.score with 0 -> Int.compare a.number b.number | order -> order

(* a number that is the smaller the better the score, but for its last bit *)
let prefix (candidate : Window.candidate) = -Int64.to_int (Int64.shift_right (Int64.bits_of_float candidate.score) 1)

(* So many are kept on the way through the lists. If nothing but words is asked for these are the ones, and otherwise some of them are left out: whoever wants more
   after all gets many more the next time. *)
let best query ~enough =
  let coming start =
    let until = Shelf.next start.shelf in
    let rec best many after t =
      let first = Query.Best.make ~prefix many better in
      let is_next (candidate : Window.candidate) = candidate.number < until && match after with Some last -> better last candidate < 0 | None -> true in
      let add candidate = if is_next candidate then Query.Best.add first candidate in
      Seq.iter (fun { candidates; _ } -> List.iter add candidates) (windows t ~from:0);
      match Query.Best.list first with
      | [] -> None
      | known -> Some { known; more = (match List.nth_opt known (many - 1) with None -> Fun.const None | last -> best (16 * many) last) }
    in
    { known = []; more = best (match enough with Some many when is_simple start -> Int.min many 16_384 | _ -> 1024) None }
  in
  first query ~scored:true coming

let count query lookup =
  let t = start lookup query ~scored:false in
  let those = if is_simple t then List.length else fun candidates -> List.length (List.filter_map (found t) candidates) in
  let sum = Seq.fold_left (fun count { candidates; _ } -> count + those candidates) 0 and room = Window.make () in
  (* a part knows how many documents have a word in one form: that is the answer if no other form is there, and none of the documents has gone *)
  let of_part (part : Segment.t) =
    let ((terms, excluded, _) as opened) = open_part t part ~from:0 in
    match List.concat terms with
    | [ { at; documents; _ } ] when is_simple t && List.is_empty excluded && part.removed = 0 -> lookup.passed.(at) <- lookup.passed.(at) + 1; documents
    | _ -> sum (read_part t room part opened)
  in
  if query.every then sum (every t ~from:0) else List.fold_left (fun count part -> count + of_part part) 0 (Shelf.parts t.shelf)
