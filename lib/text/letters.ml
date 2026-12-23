(* Three things about each letter, packed into one number: its small letter, the letter without diacritics, and whether it separates words. 0 is a letter that
   stays itself and separates nothing. They lie in pages of 256, of which most are the same empty one. *)

let bits = 21
let mask = (1 lsl bits) - 1
let small entry code = match entry land mask with 0 -> code | small -> small
let plain entry code = match (entry lsr bits) land mask with 0 -> code | plain -> plain

(* What the letter becomes of which nothing is left: no letter has this code point. *)
let nothing = mask
let separator = 1 lsl (2 * bits)
let empty = Array.make 256 0
let pages = Array.make 0x1101 empty
let entry code = Array.unsafe_get (Array.unsafe_get pages (code lsr 8)) (code land 0xff)

let add code entry =
  if pages.(code lsr 8) == empty then pages.(code lsr 8) <- Array.make 256 0;
  let page = pages.(code lsr 8) in
  page.(code land 0xff) <- page.(code land 0xff) lor entry

let each_letter f text =
  let rec go at =
    if at < String.length text then begin
      let letter = String.get_utf_8_uchar text at in
      f (Uchar.to_int (Uchar.utf_decode_uchar letter));
      go (at + Uchar.utf_decode_length letter)
    end
  in
  go 0

let () =
  let range entry (first, last) = for code = first to last do add code entry done in
  List.iter (range separator) Letter_tables.separators;
  List.iter (range (nothing lsl bits)) Letter_tables.marks;
  let rec capitals (code, last, step, behind) =
    if code <= last then begin
      add code (code + behind);
      capitals (code + step, last, step, behind)
    end
  in
  List.iter capitals Letter_tables.capitals;
  let group text =
    let base = ref 0 in
    each_letter (fun code -> if !base = 0 then base := code else add code (!base lsl bits)) text
  in
  List.iter group (String.split_on_char ' ' Letter_tables.accented);
  let row (first, bases) =
    let code = ref first in
    let next base =
      add !code (base lsl bits);
      incr code
    in
    each_letter next bases
  in
  List.iter row Letter_tables.ideographs

let separates code = entry code land separator <> 0

(* Most letters are one byte, and what becomes of them is in a table: zero for those that need a closer look. *)
type folding = { turkish : bool; case : bool; diacritics : bool; bytes : string }

let folding =
  let make n =
    let turkish = n land 1 = 1 and case = n land 2 = 2 and diacritics = n land 4 = 4 in
    let byte = function
      | '^' | '`' | '\128' .. '\255' -> '\000'
      | 'I' when turkish -> '\000'
      | c -> if case then c else Char.lowercase_ascii c
    in
    { turkish; case; diacritics; bytes = String.init 256 (fun c -> byte (Char.chr c)) }
  in
  let all = Array.init 8 make in
  fun ~turkish ~case ~diacritics -> all.(Bool.to_int turkish lor (Bool.to_int case lsl 1) lor (Bool.to_int diacritics lsl 2))

let letter { turkish; case; diacritics; _ } code =
  let code =
    if case then code else if turkish && code = Char.code 'I' then 0x131 else if turkish && code = 0x130 then Char.code 'i' else small (entry code) code
  in
  if diacritics then code else plain (entry code) code

(* ---- a text ----------------------------------------------------------------------------------------------------------- *)

(* most words do, from their first letter to the last *)
let rec stays bytes text at =
  at = String.length text
  ||
  let c = String.unsafe_get text at in
  c <> '\000' && String.unsafe_get bytes (Char.code c) = c && stays bytes text (at + 1)

let change folding text =
  (* a byte that is no letter becomes U+FFFD, of three bytes *)
  let result = Bytes.create (3 * String.length text) in
  let rec go at upto =
    if at = String.length text then Bytes.sub_string result 0 upto
    else begin
      let one = String.unsafe_get folding.bytes (Char.code (String.unsafe_get text at)) in
      if one <> '\000' then begin
        Bytes.unsafe_set result upto one;
        go (at + 1) (upto + 1)
      end
      else begin
        let decoded = String.get_utf_8_uchar text at in
        let code = letter folding (Uchar.to_int (Uchar.utf_decode_uchar decoded)) in
        let length = if code = nothing then 0 else Bytes.set_utf_8_uchar result upto (Uchar.unsafe_of_int code) in
        go (at + Uchar.utf_decode_length decoded) (upto + length)
      end
    end
  in
  go 0 0

let fold ?(turkish = false) ?(case = false) ?(diacritics = false) text =
  let folding = folding ~turkish ~case ~diacritics in
  if stays folding.bytes text 0 then text else change folding text

(* ---- a part of one ------------------------------------------------------------------------------------------------------- *)

(* whether what is left of a phrase follows in the text *)
let rec goes_on folding text at phrase from =
  from = String.length phrase
  || at < String.length text
     &&
     let c = String.unsafe_get text at in
     let one = String.unsafe_get folding.bytes (Char.code c) in
     if one <> '\000' then String.unsafe_get phrase from = one && goes_on folding text (at + 1) phrase (from + 1)
     else
       c <> '\000'
       &&
       let decoded = String.get_utf_8_uchar text at in
       let next = at + Uchar.utf_decode_length decoded in
       let code = letter folding (Uchar.to_int (Uchar.utf_decode_uchar decoded)) in
       if code = nothing then goes_on folding text next phrase from
       else
         let wanted = String.get_utf_8_uchar phrase from in
         Uchar.to_int (Uchar.utf_decode_uchar wanted) = code && goes_on folding text next phrase (from + Uchar.utf_decode_length wanted)

(* The next byte that needs a closer look, or that becomes the first of a phrase, with one behind it that may become its second. *)
let rec next bytes text at stop first second =
  if at >= stop then stop
  else
    let one = String.unsafe_get bytes (Char.code (String.unsafe_get text at)) in
    if one <> first && one <> '\000' then next bytes text (at + 1) stop first second
    else if one = '\000' || second = '\000' then at
    else
      (* behind the last byte of a string there is always another *)
      let behind = String.unsafe_get bytes (Char.code (String.unsafe_get text (at + 1))) in
      if behind = second || behind = '\000' then at else next bytes text (at + 1) stop first second

let rec is_anything_left folding text at =
  at < String.length text
  && text.[at] <> '\000'
  &&
  let decoded = String.get_utf_8_uchar text at in
  letter folding (Uchar.to_int (Uchar.utf_decode_uchar decoded)) <> nothing || is_anything_left folding text (at + Uchar.utf_decode_length decoded)

let has ~turkish ~case ~diacritics text phrase =
  let folding = folding ~turkish ~case ~diacritics and stop = String.length text in
  let byte at = if at < String.length phrase then phrase.[at] else '\000' in
  let rec from at =
    let at = next folding.bytes text at stop (byte 0) (byte 1) in
    at < stop
    && text.[at] <> '\000'
    && (goes_on folding text at phrase 0 || from (if text.[at] < '\128' then at + 1 else at + Uchar.utf_decode_length (String.get_utf_8_uchar text at)))
  in
  if phrase = "" then is_anything_left folding text 0 else from 0
