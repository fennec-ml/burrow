let rec has_from i s c = i < String.length s && (String.unsafe_get s i = c || has_from (i + 1) s c)
let has s c = has_from 0 s c

let is_lead c = Char.code c land 0xc0 <> 0x80

(* a byte begins with as many ones as its character has bytes, and with a single one inside of a character *)
let rec ones c n = if (Char.code c lsl n) land 0x80 = 0 then n else ones c (n + 1)
let size c = if c < '\x80' then 1 else match ones c 1 with 1 -> 0 | n -> n

let is_ascii s =
  let bits = ref 0 in
  for i = 0 to String.length s - 1 do
    bits := !bits lor Char.code (String.unsafe_get s i)
  done;
  !bits < 0x80

let is_valid s = is_ascii s || String.is_valid_utf_8 s
let broken code op = Refused.refuse code "%s: this is no UTF-8" op

(* also from the end, as there would be another character *)
let rec next s i = if i + 1 < String.length s && not (is_lead s.[i + 1]) then next s (i + 1) else i + 1

let points ?(from = 0) s until =
  let n = ref 0 in
  for i = from to until - 1 do
    if is_lead (String.unsafe_get s i) then incr n
  done;
  !n

let rec same s i sub k = k = String.length sub || (String.unsafe_get s (i + k) = String.unsafe_get sub k && same s i sub (k + 1))
let is_at s sub i = i + String.length sub <= String.length s && same s i sub 0

let index s sub ~from ~until =
  let last = until - String.length sub in
  let rec go i = if i > last then -1 else if same s i sub 0 then i else go (i + 1) in
  go from
