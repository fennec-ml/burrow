let text_of text = match String.index_opt text '\000' with Some length -> String.sub text 0 length | None -> text

(* What each byte is: 'w' in a word, ' ' between words, '\'' the apostrophe, '.' the end, and '*' the first of a letter of several. *)
let kinds =
  let kind = function '\000' -> '.' | '\'' -> '\'' | '\128' .. '\255' -> '*' | c -> if Letters.separates (Char.code c) then ' ' else 'w' in
  String.init 256 (fun byte -> kind (Char.chr byte))

(* The next byte that is not surely in the same word. *)
let rec skip kinds text at stop =
  if at < stop && String.unsafe_get kinds (Char.code (String.unsafe_get text at)) = 'w' then skip kinds text (at + 1) stop else at

let iter ~apostrophe text word =
  let words = ref 0 in
  let ends first last =
    if first < last then begin
      word first last;
      incr words;
      Query.Pace.at !words
    end
  in
  let rec go first at =
    let at = skip kinds text at (String.length text) in
    if at = String.length text then ends first at
    else
      match String.unsafe_get kinds (Char.code (String.unsafe_get text at)) with
      | '.' -> ends first at
      | '\'' when apostrophe -> go first (at + 1)
      | '*' ->
        let letter = String.get_utf_8_uchar text at in
        let next = at + Uchar.utf_decode_length letter in
        if Letters.separates (Uchar.to_int (Uchar.utf_decode_uchar letter)) then begin
          ends first at;
          go next next
        end
        else go first next
      | _ ->
        ends first at;
        go (at + 1) (at + 1)
  in
  go 0 0
