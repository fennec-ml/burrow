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

(* ---- looking for one text in another --------------------------------------------------------------------------- *)

(* how much of [sub] stands at [i], where the first [k] do *)
let rec agree s i sub k = if k < String.length sub && String.unsafe_get s (i + k) = String.unsafe_get sub k then agree s i sub (k + 1) else k
let is_at s sub i = i + String.length sub <= String.length s && agree s i sub 0 = String.length sub

(* For each beginning of [sub] the length of the longest shorter one with which it ends, or -1. *)
let borders sub =
  let t = Array.make (String.length sub + 1) (-1) in
  let rec longer c k = if k >= 0 && sub.[k] <> c then longer c t.(k) else k + 1 in
  String.iteri (fun i c -> Pace.at i; t.(i + 1) <- longer c t.(i)) sub;
  t

(* What agreed says where to go on, and is not compared again: this takes no longer than the two texts are. *)
let steadily s sub ~last i =
  let borders = borders sub in
  let rec go i k =
    if i > last then -1
    else begin
      Pace.at i;
      let k = agree s i sub k in
      if k = String.length sub then i else go (i + k - borders.(k)) (Int.max 0 borders.(k))
    end
  in
  go i 0

let rec seek c s i n = if i < n && String.unsafe_get s i <> c then seek c s (i + 1) n else i

(* Nearly always the first characters tell. Where they agree again and again, as those of "aaab" do in "aaaaaaaa", it is worth the table. *)
let index s sub ~from ~until =
  let last = until - String.length sub in
  let rec go i in_vain =
    let i = seek sub.[0] s i (last + 1) in
    if i > last then -1
    else
      let k = agree s i sub 0 in
      if k = String.length sub then i else if in_vain + k > 1000 + (2 * (i - from)) then steadily s sub ~last i else go (i + 1) (in_vain + k)
  in
  if sub <> "" then go from 0 else if from <= last then from else -1
