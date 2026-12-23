let has s c =
  let rec go i = i < String.length s && (String.unsafe_get s i = c || go (i + 1)) in
  go 0

let is_lead c = Char.code c land 0xc0 <> 0x80

(* also from one byte after the end, as there would be another character *)
let rec next s i = if i + 1 < String.length s && not (is_lead s.[i + 1]) then next s (i + 1) else i + 1
let rec previous s i = if i > 1 && not (is_lead s.[i - 1]) then previous s (i - 1) else i - 1

let points ?(from = 0) s until =
  let n = ref 0 in
  for i = from to until - 1 do
    if is_lead (String.unsafe_get s i) then incr n
  done;
  !n

let offset ?(from = 0) s point =
  let length = String.length s in
  let rec go at left = if left = 0 || at >= length then at else go (next s at) (left - 1) in
  if point >= length - from then length else go from point

let is_at s sub i =
  let n = String.length sub in
  let rec same k = k = n || (String.unsafe_get s (i + k) = String.unsafe_get sub k && same (k + 1)) in
  i + n <= String.length s && same 0

let index s sub ~from ~until =
  let last = until - String.length sub in
  let rec go i = if i > last then -1 else if is_at s sub i then i else go (i + 1) in
  go from
