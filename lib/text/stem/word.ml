type set = Bytes.t

let highest = 0x500

let set text =
  let bits = Bytes.make highest '\000' in
  let rec go i =
    if i < String.length text then begin
      let letter = String.get_utf_8_uchar text i in
      Bytes.set bits (Uchar.to_int (Uchar.utf_decode_uchar letter)) '\001';
      go (i + Uchar.utf_decode_length letter)
    end
  in
  go 0;
  bits

let next word at = at + Uchar.utf_decode_length (String.get_utf_8_uchar word at)

let previous word at =
  let rec start i = if i > 0 && Char.code word.[i] land 0xc0 = 0x80 then start (i - 1) else i in
  start (at - 1)

let member set word at =
  let code = Uchar.to_int (Uchar.utf_decode_uchar (String.get_utf_8_uchar word at)) in
  code < highest && Bytes.get set code <> '\000'

let here set word at = at < String.length word && member set word at
let before set word at = at > 0 && member set word (previous word at)
let other_before set word at = at > 0 && not (member set word (previous word at))
let letters word = String.fold_left (fun n c -> if Char.code c land 0xc0 = 0x80 then n else n + 1) 0 word

let consonants ?(first = "") ?(between = "") ?(after = "") ?(also = fun _ -> None) vowels word =
  let marked = Bytes.of_string word in
  let length = String.length word in
  let is_one text at = at < length && String.contains text word.[at] in
  let capital at = Bytes.set marked at (Char.uppercase_ascii word.[at]) in
  let is_vowel at = Bytes.get marked at = word.[at] && here vowels word at in
  if is_one first 0 then capital 0;
  let rec go at =
    if at < length then begin
      let second = next word at in
      if is_vowel at && ((is_one between second && here vowels word (second + 1)) || is_one after second) then capital second
      else Option.iter capital (also at);
      go second
    end
  in
  go 0;
  Bytes.unsafe_to_string marked

let vowels_again marks word = String.map (fun c -> if String.contains marks c then Char.lowercase_ascii c else c) word

let rec find inside set word at =
  if at >= String.length word then None else if member set word at = inside then Some (next word at) else find inside set word (next word at)

let past set word at = find true set word at
let past_other set word at = find false set word at
let region set word at = Option.value (Option.bind (past set word at) (past_other set word)) ~default:(String.length word)

let regions set word =
  let first = region set word 0 in
  (first, region set word first)

let late_region set word =
  if letters word < 3 then String.length word else Int.max (region set word 0) (next word (next word (next word 0)))

let romance_region set word =
  let length = String.length word in
  let second = if length = 0 then 0 else next word 0 in
  let place =
    if second >= length then None
    else if not (member set word second) then past set word (next word second)
    else if member set word 0 then past_other set word (next word second)
    else if next word second < length then Some (next word (next word second))
    else None
  in
  Option.value place ~default:length

type 'a table = (string * 'a) list

(* The longest come first, so the first that fits is the longest. *)
let table entries =
  List.concat_map (fun (texts, entry) -> List.map (fun text -> (text, entry)) (String.split_on_char ' ' texts)) entries
  |> List.stable_sort (fun (a, _) (b, _) -> Int.compare (String.length b) (String.length a))

let ends word what at =
  let length = String.length what in
  let start = at - length in
  let rec same i = i < 0 || (String.unsafe_get word (start + i) = String.unsafe_get what i && same (i - 1)) in
  start >= 0 && same (length - 1)

let ending ?(from = 0) table word =
  let length = String.length word in
  let fits (text, _) = length - String.length text >= from && ends word text length in
  Option.map (fun (text, entry) -> (length - String.length text, entry)) (List.find_opt fits table)

let upto word at = String.sub word 0 at
let from word at = String.sub word at (String.length word - at)
let without_last word = upto word (previous word (String.length word))

let replace pairs word =
  let result = Buffer.create (String.length word) in
  let starts at (what, _) = String.length what <= String.length word - at && ends word what (at + String.length what) in
  let rec go at =
    if at < String.length word then
      match List.find_opt (starts at) pairs with
      | Some (what, by) ->
          Buffer.add_string result by;
          go (at + String.length what)
      | None ->
          Buffer.add_char result word.[at];
          go (at + 1)
  in
  go 0;
  Buffer.contents result
