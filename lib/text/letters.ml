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

let fold ?(turkish = false) ?(case = false) ?(diacritics = false) text =
  let result = Buffer.create (String.length text) in
  let add code =
    let code =
      if case then code else if turkish && code = Char.code 'I' then 0x131 else if turkish && code = 0x130 then Char.code 'i' else small (entry code) code
    in
    let code = if diacritics then code else plain (entry code) code in
    if code <> nothing then Buffer.add_utf_8_uchar result (Uchar.unsafe_of_int code)
  in
  each_letter add text;
  Buffer.contents result
