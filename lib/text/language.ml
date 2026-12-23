type t = { name : string; turkish : bool; apostrophe : bool; stop_words : string array; stem : string -> string }

let language name code ?(turkish = false) ?(apostrophe = false) stop_words stem =
  ([ name; code ], { name; turkish; apostrophe; stop_words = Array.of_list (String.split_on_char ' ' stop_words); stem })

let none = { name = "none"; turkish = false; apostrophe = false; stop_words = [||]; stem = Fun.id }

let languages =
  [ ([ "none" ], none); language "danish" "da" Stop_words.danish Danish.stem; language "dutch" "nl" Stop_words.dutch Dutch.stem;
    language "english" "en" ~apostrophe:true Stop_words.english English.stem; language "finnish" "fi" Stop_words.finnish Finnish.stem;
    language "french" "fr" Stop_words.french French.stem; language "german" "de" Stop_words.german German.stem;
    language "hungarian" "hu" Stop_words.hungarian Hungarian.stem; language "italian" "it" Stop_words.italian Italian.stem;
    language "norwegian" "nb" Stop_words.norwegian Norwegian.stem; language "portuguese" "pt" Stop_words.portuguese Portuguese.stem;
    language "romanian" "ro" Stop_words.romanian Romanian.stem; language "russian" "ru" Stop_words.russian Russian.stem;
    language "spanish" "es" Stop_words.spanish Spanish.stem; language "swedish" "sv" Stop_words.swedish Swedish.stem;
    language "turkish" "tr" ~turkish:true Stop_words.turkish Turkish.stem ]

let of_name name =
  let name = String.lowercase_ascii name in
  List.find_map (fun (names, language) -> if List.mem name names then Some language else None) languages

(* Nothing is left of U+FEFF in a word, whatever counts. *)
let whole word =
  if not (String.contains word '\xef') then word
  else begin
    let result = Buffer.create (String.length word) in
    let rec go at =
      if at < String.length word then begin
        let letter = String.get_utf_8_uchar word at in
        if Uchar.utf_decode_uchar letter <> Uchar.bom then Buffer.add_utf_8_uchar result (Uchar.utf_decode_uchar letter);
        go (at + Uchar.utf_decode_length letter)
      end
    in
    go 0;
    Buffer.contents result
  end

(* as the stop words and the stemmers want it *)
let small language word = Letters.fold ~turkish:language.turkish ~diacritics:true (whole word)

let stem ?(case = false) ?diacritics language word =
  Letters.fold ~case:true ?diacritics (language.stem (if case then whole word else small language word))

let is_stop_word language small =
  let words = language.stop_words in
  let rec search low high =
    low < high
    &&
    let middle = (low + high) / 2 in
    match String.compare small words.(middle) with 0 -> true | order when order < 0 -> search low middle | _ -> search (middle + 1) high
  in
  small = "" || search 0 (Array.length words)

let leaves_out language word = is_stop_word language (small language word)

(* A phrase is looked for in the form, and there U+FEFF is a letter. *)
let known_by language word =
  let form = Letters.fold ~turkish:language.turkish ~diacritics:true word in
  let small = whole form in
  if is_stop_word language small then None else Some (Letters.fold ~case:true (language.stem small), Letters.fold ~case:true form)
