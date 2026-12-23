open Query

(* The first byte says that it is a number. The second one says how long it is, and has a part of the value if there is room. *)
let add_weight out rest = Elements.add out (0x0f000000 lor rest) Elements.common

(* up to 1042489, in two to four bytes *)
let small value =
  let n = value - 74 in
  let m = n - (40 * 254) in
  if n < 0 then Some ((2 + value) lsl 16)
  else if m < 0 then Some (((76 + (n / 254)) lsl 16) lor ((2 + (n mod 254)) lsl 8))
  else if m < 16 * 64516 then Some (((116 + (m / 64516)) lsl 16) lor ((2 + (m / 254 mod 254)) lsl 8) lor (2 + (m mod 254)))
  else None

(* a longer one: how many pairs of digits, and then these, three to a weight. Pairs of zeros at the end are left out *)
let large out digits =
  let n = String.length digits in
  let pairs = (n + 1) / 2 in
  let digit i = if i < 0 then 0 else Char.code digits.[i] - 48 in
  let pair i = (10 * digit (n - (2 * (pairs - i)))) + digit (n - (2 * (pairs - i)) + 1) in
  let rec used i = if pair (i - 1) = 0 then used (i - 1) else i in
  let last = used pairs in
  let byte i = if i = 0 then 128 + pairs else if i > last then 0 else 11 + (2 * pair (i - 1)) - if i = last then 1 else 0 in
  let rec write i =
    if i <= last then begin
      add_weight out ((byte i lsl 16) lor (byte (i + 1) lsl 8) lor byte (i + 2));
      write (i + 3)
    end
  in
  write 0

let rec add ?(from = 0) out digits =
  Pace.step ();
  let n = String.length digits in
  let rec zeros i = if i < n - 1 && digits.[i] = '0' then zeros (i + 1) else i in
  let from = zeros from in
  let until = Int.min n (from + 254) in
  let part = String.sub digits from (until - from) in
  (match if until - from <= 7 then small (int_of_string part) else None with Some rest -> add_weight out rest | None -> large out part);
  if until < n then add ~from:until out digits
