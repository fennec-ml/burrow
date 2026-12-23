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

let next word at = if word.[at] < '\128' then at + 1 else at + Uchar.utf_decode_length (String.get_utf_8_uchar word at)

let previous word at =
  let rec start i = if i > 0 && Char.code word.[i] land 0xc0 = 0x80 then start (i - 1) else i in
  start (at - 1)

let member set word at =
  let c = word.[at] in
  if c < '\128' then Bytes.unsafe_get set (Char.code c) <> '\000'
  else
    let code = Uchar.to_int (Uchar.utf_decode_uchar (String.get_utf_8_uchar word at)) in
    code < highest && Bytes.unsafe_get set code <> '\000'

let here set word at = at < String.length word && member set word at
let before set word at = at > 0 && member set word (previous word at)
let other_before set word at = at > 0 && not (member set word (previous word at))

let letters word =
  let rec go n at = if at = String.length word then n else go (if Char.code (String.unsafe_get word at) land 0xc0 = 0x80 then n else n + 1) (at + 1) in
  go 0 0

let rec is_in text c at = at < String.length text && (String.unsafe_get text at = c || is_in text c (at + 1))

let consonants ?(first = "") ?(between = "") ?(after = "") ?(also = fun _ -> None) vowels word =
  let marked = Bytes.of_string word in
  let length = String.length word in
  let is_one text at = at < length && is_in text word.[at] 0 in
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

let vowels_again marks word =
  if String.exists (fun c -> is_in marks c 0) word then String.map (fun c -> if is_in marks c 0 then Char.lowercase_ascii c else c) word else word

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

(* The endings that end with this byte, the longest first: the first that fits is the longest. *)
type 'a table = char -> (string * 'a) list

let table entries =
  let all = List.concat_map (fun (texts, entry) -> List.map (fun text -> (text, entry)) (String.split_on_char ' ' texts)) entries in
  let all = List.stable_sort (fun (a, _) (b, _) -> Int.compare (String.length b) (String.length a)) all in
  let by_last = Array.init 256 (fun last -> List.filter (fun (text, _) -> Char.code text.[String.length text - 1] = last) all) in
  fun last -> by_last.(Char.code last)

let ends word what at =
  let length = String.length what in
  let start = at - length in
  let rec same i = i < 0 || (String.unsafe_get word (start + i) = String.unsafe_get what i && same (i - 1)) in
  start >= 0 && same (length - 1)

let ending ?(from = 0) table word =
  let length = String.length word in
  let rec first = function
    | [] -> None
    | (text, entry) :: others -> if length - String.length text >= from && ends word text length then Some (length - String.length text, entry) else first others
  in
  if length = 0 then None else first (table word.[length - 1])

let upto word at = String.sub word 0 at
let from word at = String.sub word at (String.length word - at)
let without_last word = upto word (previous word (String.length word))

let replace pairs word =
  let result = Buffer.create (String.length word) in
  let starts at (what, _) = String.length what <= String.length word - at && ends word what (at + String.length what) in
  let may_have (what, _) = is_in word what.[0] 0 in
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
  if List.exists may_have pairs then begin
    go 0;
    Buffer.contents result
  end
  else word
