type t = { strings : Score.strings; odd : bool; languages : Language.t list }

(* whether nothing is left in a phrase of what is between two words *)
let vanishes text first last =
  first < last && match text.[first] with '^' | '`' | '\xe2' -> Letters.fold (String.sub text first (last - first)) = "" | _ -> false

(* the form of a longer word may have lost its end: a letter can become one of more bytes, but not of twice as many *)
let longest = Term.longest / 2

let document vocabulary fields doc found =
  let first = Vocabulary.new_string vocabulary in
  let this = ref first and strings = ref [] and words = ref [] and odd = ref false and languages = ref [] in
  let string text ~weight (language : Language.t) =
    Query.Pace.step ();
    if not (List.memq language !languages) then languages := language :: !languages;
    let table = Vocabulary.table vocabulary language and string = !this in
    let length = ref 0 and behind = ref max_int and last_word = ref Vocabulary.left_out in
    let word from upto =
      if vanishes text !behind from || upto - from > longest then odd := true;
      behind := upto;
      let word = Vocabulary.find table text from upto in
      if word != Vocabulary.left_out then begin
        incr length;
        last_word := word;
        if Vocabulary.count word ~string ~first then words := word :: !words
      end
    in
    Words.iter ~apostrophe:language.apostrophe text word;
    if !length > 0 then begin
      let whole = !length = 1 && String.starts_with ~prefix:(Term.of_stem (String.lowercase_ascii (Words.text_of text))) !last_word.key in
      strings := Score.string_ ~weight ~length:!length ~whole :: !strings;
      this := Vocabulary.new_string vocabulary
    end
  in
  Fields.iter fields doc string;
  let strings = Score.strings (Array.of_list (List.rev !strings)) in
  let longest = first + strings.longest in
  let places (word : Vocabulary.word) : Postings.places =
    if word.string = longest && word.before = [] then if word.times = 1 then Postings.once else { longest = word.times; others = [] }
    else
      let of_longest, others = List.partition (fun (string, _) -> string = longest - first) ((word.string - first, word.times) :: word.before) in
      { longest = List.fold_left (fun _ (_, times) -> times) 0 of_longest; others = List.rev others }
  in
  let tell word = found word (places word) in
  List.iter tell !words;
  { strings; odd = !odd; languages = !languages }
