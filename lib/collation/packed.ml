type t = { text : string; mutable at : int }

let read text = { text; at = 0 }
let finished t = t.at >= String.length t.text

let digit = function
  | 'A' .. 'Z' as c -> Char.code c - 65
  | 'a' .. 'z' as c -> Char.code c - 71
  | '0' .. '9' as c -> Char.code c + 4
  | '+' -> 62
  | _ -> 63

let rec number t =
  let d = digit t.text.[t.at] in
  t.at <- t.at + 1;
  if d < 32 then d else d - 32 + (32 * number t)

let signed t = match number t with n when n land 1 = 0 -> n / 2 | n -> -(n + 1) / 2

let rec each t f = if not (finished t) then begin f (); each t f end
