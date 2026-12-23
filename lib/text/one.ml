let contains text part =
  let last = String.length text - String.length part in
  let rec is_at at i = i = String.length part || (String.unsafe_get text (at + i) = String.unsafe_get part i && is_at at (i + 1)) in
  let rec from at =
    at <= last
    && match String.index_from_opt text at part.[0] with Some at -> at <= last && (is_at at 1 || from (at + 1)) | None -> false
  in
  part = "" || from 0

let texts fields doc =
  let all = ref [] in
  Fields.iter fields doc (fun text ~weight:_ language -> let text = Words.text_of text in if text <> "" then all := (language, text) :: !all);
  !all

let has_phrases (search : Search.t) texts =
  let texts = List.map (fun (language, text) -> (language, Search.fold search language text)) texts in
  let is_there phrase = List.exists (fun (language, text) -> contains text (Search.in_language language phrase)) texts in
  List.for_all is_there search.phrases && not (List.exists is_there search.not_phrases)

(* the words that a language leaves out are there for another *)
let has_terms ({ case; diacritics; _ } : Search.t) texts terms =
  let among ((language : Language.t), text) =
    let found = ref false in
    let word first last = if not !found then found := List.mem (Language.stem ~case ~diacritics language (String.sub text first (last - first))) terms in
    Words.iter ~apostrophe:language.apostrophe text word;
    !found
  in
  terms <> [] && List.exists among texts

let holds fields (search : Search.t) doc =
  let texts = texts fields doc in
  Option.fold ~none:true ~some:(has_terms search texts) search.exact
  && (not (has_terms search texts search.not_terms))
  && has_phrases search texts

let terms (fields : Fields.t) ?(only = Fun.const true) doc =
  let found = ref [] in
  let word ({ key; _ } : Vocabulary.word) places = if only key then found := (Term.stem key, places) :: !found in
  let { Analysis.strings; _ } = Vocabulary.use (fun vocabulary -> Analysis.document vocabulary fields doc word) in
  (* a term has one place in the order for each of its forms *)
  let rec scores = function
    | (term, places) :: (same, others) :: rest when String.equal term same -> scores ((term, Postings.join places others) :: rest)
    | (term, places) :: rest -> (term, Score.of_places fields.counts strings places) :: scores rest
    | [] -> []
  in
  let found = List.map (fun (term, places) -> (term, Score.places strings places)) !found in
  scores (List.sort (fun (a, _) (b, _) -> String.compare a b) found)

let score fields (search : Search.t) =
  let stems = List.map Term.of_stem search.terms in
  let only key = List.exists (fun stem -> String.starts_with ~prefix:stem key) stems in
  fun doc ->
    let found = terms fields ~only doc in
    if found <> [] && holds fields search doc then Some (List.fold_left (fun sum (_, score) -> sum +. score) 0. found) else None
