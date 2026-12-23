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

(* most words do, from their first letter to the last *)
let rec stays ~case text at =
  at = String.length text
  || match String.unsafe_get text at with 'A' .. 'Z' when not case -> false | '^' | '`' | '\128' .. '\255' -> false | _ -> stays ~case text (at + 1)

let change ~turkish ~case ~diacritics text =
  let folded code =
    let code =
      if case then code else if turkish && code = Char.code 'I' then 0x131 else if turkish && code = 0x130 then Char.code 'i' else small (entry code) code
    in
    if diacritics then code else plain (entry code) code
  in
  (* a byte that is no letter becomes U+FFFD, of three bytes *)
  let result = Bytes.create (3 * String.length text) in
  let rec go at upto =
    if at = String.length text then Bytes.sub_string result 0 upto
    else
      let c = String.unsafe_get text at in
      (* most letters are of ASCII, and of these only two can vanish *)
      if c < '\128' && c <> '^' && c <> '`' && not (turkish && c = 'I') then begin
        Bytes.unsafe_set result upto (if case then c else Char.lowercase_ascii c);
        go (at + 1) (upto + 1)
      end
      else begin
        let letter = String.get_utf_8_uchar text at in
        let code = folded (Uchar.to_int (Uchar.utf_decode_uchar letter)) in
        let length = if code = nothing then 0 else Bytes.set_utf_8_uchar result upto (Uchar.unsafe_of_int code) in
        go (at + Uchar.utf_decode_length letter) (upto + length)
      end
  in
  go 0 0

let fold ?(turkish = false) ?(case = false) ?(diacritics = false) text = if stays ~case text 0 then text else change ~turkish ~case ~diacritics text
