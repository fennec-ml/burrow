type phrase = { text : string; folded : string; turkish : string; terms : Term.Set.t }

type t = {
  language : Language.t;
  case : bool;
  diacritics : bool;
  terms : Term.Set.t;
  phrases : phrase list;
  not_terms : Term.Set.t;
  not_phrases : phrase list;
  exact : Term.Set.t option;
}

(* ---- what is written there ----------------------------------------------------------------------------- *)

type written = { words : string list; quoted : string list; not_words : string list; not_quoted : string list }

(* MongoDB does not count a tab among them. *)
let is_blank = function ' ' | '\n' | '\011' | '\012' | '\r' -> true | _ -> false

(* A zero byte is the end of the words, or of those that are excluded if it is among them. Phrases go on, and one that has it is in no text. *)
let read (language : Language.t) text =
  let found = ref { words = []; quoted = []; not_words = []; not_quoted = [] } in
  let excluded = ref false and quote = ref None in
  let words_end = ref false and not_words_end = ref false in
  let part first last = String.sub text first (last - first) in
  let after_blank at = if !quote = None && (at = 0 || is_blank text.[at - 1]) then excluded := false in
  let phrase first last =
    let text = part first last in
    found := if !excluded then { !found with not_quoted = text :: !found.not_quoted } else { !found with quoted = text :: !found.quoted }
  in
  let sign at =
    let starts = at = 0 || is_blank text.[at - 1] in
    after_blank at;
    match (text.[at], !quote) with
    | '"', None -> quote := Some (at + 1)
    | '"', Some first ->
      phrase first at;
      quote := None
    | '-', None when starts -> excluded := true
    | '\000', _ when not !excluded -> words_end := true
    | '\000', None -> not_words_end := true
    | _ -> ()
  in
  let seen = ref 0 in
  let signs_until at = for at = !seen to at - 1 do sign at done in
  let word first last =
    signs_until first;
    seen := last;
    after_blank first;
    let word = part first last in
    if not (!excluded || !words_end) then found := { !found with words = word :: !found.words }
    else if !excluded && !quote = None && not !not_words_end then found := { !found with not_words = word :: !found.not_words }
  in
  let words_of first last = Words.iter ~apostrophe:language.apostrophe (part first last) (fun a b -> word (first + a) (first + b)) in
  let rec from first =
    match String.index_from_opt text first '\000' with
    | Some zero ->
      words_of first zero;
      from (zero + 1)
    | None -> words_of first (String.length text)
  in
  from 0;
  signs_until (String.length text);
  !found

(* ---- what it asks for ------------------------------------------------------------------------------------- *)

(* To MongoDB the case of a phrase never counts in a Turkish text. *)
let folded ~turkish ~case ~diacritics text =
  Query.Pace.after (String.length text / 8);
  Letters.fold ~turkish ~case:(case && not turkish) ~diacritics text

let make ?(case = false) ?(diacritics = false) ~language text =
  let { words; quoted; not_words; not_quoted } = read language text in
  let terms ~case ~diacritics words =
    let terms = ref Term.Set.empty in
    let add at word =
      Query.Pace.at at;
      if not (Language.leaves_out language word) then terms := Term.Set.add (Language.stem ~case ~diacritics language word) !terms
    in
    List.iteri add words;
    !terms
  in
  let words_of text =
    let words = ref [] in
    Words.iter ~apostrophe:language.apostrophe text (fun first last -> words := String.sub text first (last - first) :: !words);
    !words
  in
  let phrase text =
    Query.Pace.step ();
    { text;
      folded = folded ~turkish:false ~case ~diacritics text;
      turkish = folded ~turkish:true ~case ~diacritics text;
      terms = terms ~case:false ~diacritics:false (words_of text) }
  in
  { language;
    case;
    diacritics;
    terms = terms ~case:false ~diacritics:false words;
    phrases = List.rev_map phrase quoted;
    not_terms = terms ~case ~diacritics not_words;
    not_phrases = List.rev_map phrase not_quoted;
    exact = (if case || diacritics then Some (terms ~case ~diacritics words) else None) }

let is_in { case; diacritics; _ } (language : Language.t) text phrase =
  let turkish = language.turkish in
  Query.Pace.step ();
  Query.Pace.after (String.length text / 8);
  Letters.has ~turkish ~case:(case && not turkish) ~diacritics text (if turkish then phrase.turkish else phrase.folded)
