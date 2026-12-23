type t = Finite of { neg : bool; digits : string; exp : int } | Infinity of { neg : bool } | Nan

let digits_kept = 34
let least = -6176 and most = 6111
let zero = Finite { neg = false; digits = "0"; exp = 0 }
let zeros n = String.make n '0'
let longer digits n = if n = 0 then digits else digits ^ zeros n
let is_zero digits = String.for_all (fun c -> c = '0') digits

let strip s =
  let n = String.length s in
  let rec first i = if i < n - 1 && s.[i] = '0' then first (i + 1) else i in
  if n = 0 then "0" else match first 0 with 0 -> s | i -> String.sub s i (n - i)

(* without the last [n] digits *)
let shorten mode ~neg s n =
  let len = String.length s in
  let kept = if n < len then String.sub s 0 (len - n) else "0" in
  let nothing_after i = let from = Int.max 0 (len - n + i) in is_zero (String.sub s from (len - from)) in
  let up =
    match mode with
    | `Down -> false
    | `Floor -> neg && not (nothing_after 0)
    | `Ceil -> (not neg) && not (nothing_after 0)
    | `Even ->
      n <= len
      && (s.[len - n] > '5' || (s.[len - n] = '5' && ((not (nothing_after 1)) || Char.code kept.[String.length kept - 1] land 1 = 1)))
  in
  if up then Natural.(to_string (add (of_string kept) (of_int 1))) else kept

let make ?(precision = digits_kept) ?(mode = `Even) ~neg ~digits ~exp () =
  let digits = strip digits in
  let extra = Int.max (String.length digits - precision) (least - exp) in
  let digits, exp = if extra > 0 then (shorten mode ~neg digits extra, exp + extra) else (digits, exp) in
  (* 99…9 rounds up to a digit more, which is a zero *)
  let digits, exp = if String.length digits > precision then (String.sub digits 0 precision, exp + 1) else (digits, exp) in
  if exp <= most then Finite { neg; digits; exp }
  else if digits = "0" then Finite { neg; digits; exp = most }
  else if String.length digits + exp - most <= precision then Finite { neg; digits = longer digits (exp - most); exp = most }
  else Infinity { neg }

(* ---- as text ----------------------------------------------------------------- *)

let of_string ?(exact = false) s =
  let n = String.length s in
  let char i = if i < n then s.[i] else '\000' in
  let rec digits i = match char i with '0' .. '9' -> digits (i + 1) | _ -> i in
  let is_sign c = c = '-' || c = '+' in
  let neg = char 0 = '-' in
  let first = if is_sign (char 0) then 1 else 0 in
  let point = digits first in
  let last = if char point = '.' then digits (point + 1) else point in
  let part = Int.max 0 (last - point - 1) in
  if point - first + part = 0 then
    match String.lowercase_ascii (String.sub s first (n - first)) with "inf" | "infinity" -> Some (Infinity { neg }) | "nan" -> Some Nan | _ -> None
  else
    let before = String.sub s first (point - first) in
    let all = if part = 0 then before else before ^ String.sub s (point + 1) part in
    let finished exp =
      let exp = exp - part in
      let loses n = n > 0 && not (is_zero (String.sub all (String.length all - n) n)) in
      (* one that is out of reach is none *)
      if loses (Int.min (String.length all) (least - exp)) || (exact && loses (String.length (strip all) - digits_kept)) then None
      else match make ~mode:`Down ~neg ~digits:all ~exp () with Finite _ as d -> Some d | _ -> None
    in
    if last = n then finished 0
    else
      let power = if is_sign (char (last + 1)) then last + 2 else last + 1 in
      let finish = digits power in
      if not ((char last = 'e' || char last = 'E') && finish = n && finish > power) then None
      else
        let exp = if n - power > 9 then 999_999_999 else int_of_string (String.sub s power (n - power)) in
        finished (if char (last + 1) = '-' then -exp else exp)

let to_string = function
  | Nan -> "NaN"
  | Infinity { neg } -> if neg then "-Infinity" else "Infinity"
  | Finite { neg; digits; exp } ->
    let len = String.length digits in
    let adjusted = exp + len - 1 in
    let body =
      if exp = 0 then digits
      else if exp < 0 && adjusted >= -6 then
        if len > -exp then String.sub digits 0 (len + exp) ^ "." ^ String.sub digits (len + exp) (-exp) else "0." ^ zeros (-exp - len) ^ digits
      else
        let part = if len = 1 then digits else String.sub digits 0 1 ^ "." ^ String.sub digits 1 (len - 1) in
        part ^ (if adjusted >= 0 then "E+" else "E") ^ string_of_int adjusted
    in
    if neg then "-" ^ body else body

(* ---- other numbers ------------------------------------------------------------ *)

let of_int64 n =
  if n = 0L then zero
  else
    let s = Int64.to_string n in
    if n < 0L then Finite { neg = true; digits = String.sub s 1 (String.length s - 1); exp = 0 } else Finite { neg = false; digits = s; exp = 0 }

(* 1.500 is 15 × 10^-1 *)
let trim_zeros ?(until = max_int) digits exp =
  let rec go n exp = if n > 1 && digits.[n - 1] = '0' && exp < until then go (n - 1) (exp + 1) else (n, exp) in
  let n, exp = go (String.length digits) exp in
  (String.sub digits 0 n, exp)

(* Of a double that has more digits than that all the wanted ones are kept, also the zeros at their end; sixty tell whether it has. *)
let of_float ?digits:(wanted = 15) f =
  if Float.is_nan f then Nan
  else
    let neg = Float.sign_bit f in
    if not (Float.is_finite f) then Infinity { neg }
    else if f = 0. then Finite { neg; digits = "0"; exp = 0 }
    else
      let shown = if wanted < digits_kept then digits_kept else 60 in
      let s = Printf.sprintf "%.*e" (shown - 1) (Float.abs f) in
      let digits = String.sub s 0 1 ^ String.sub s 2 (shown - 1) in
      let exp = int_of_string (String.sub s (shown + 2) (String.length s - shown - 2)) - shown + 1 in
      let digits, exp = if wanted < digits_kept then (digits, exp) else trim_zeros digits exp in
      make ~precision:wanted ~neg ~digits ~exp ()

let to_float = function
  | Nan -> Float.nan
  | Infinity { neg } -> if neg then Float.neg_infinity else Float.infinity
  | Finite _ as d -> float_of_string (to_string d)

let rescale mode ~places = function
  | Finite { neg; digits; exp } when exp < -places -> Finite { neg; digits = shorten mode ~neg digits (-places - exp); exp = -places }
  | Finite { neg; digits = "0"; _ } -> Finite { neg; digits = "0"; exp = -places }
  | Finite { neg; digits; exp } ->
    let more = Int.max 0 (Int.min (exp + places) (digits_kept - String.length digits)) in
    Finite { neg; digits = longer digits more; exp = exp - more }
  | d -> d

let whole mode d = match rescale mode ~places:0 d with Finite { exp = 0; _ } as d -> d | _ -> Nan

let to_int64 = function
  | Finite { digits = "0"; _ } -> Some 0L
  | Finite { neg; digits; exp } when String.length digits + exp < 20 ->
    let n = if exp < 0 then shorten `Down ~neg digits (-exp) else longer digits exp in
    Int64.of_string_opt (if neg then "-" ^ n else n)
  | _ -> None

(* ---- order --------------------------------------------------------------------- *)

let compare a b =
  let class_of = function Nan -> 0 | Infinity { neg = true } -> 1 | Finite _ -> 2 | Infinity { neg = false } -> 3 in
  match (a, b) with
  | Finite { digits = "0"; _ }, Finite { digits = "0"; _ } -> 0
  | Finite { digits = "0"; _ }, Finite b -> if b.neg then 1 else -1
  | Finite a, Finite { digits = "0"; _ } -> if a.neg then -1 else 1
  | Finite a, Finite b ->
    if a.neg <> b.neg then if a.neg then -1 else 1
    else
      let la = String.length a.digits and lb = String.length b.digits in
      let c =
        match Int.compare (a.exp + la) (b.exp + lb) with
        | 0 -> let len = Int.max la lb in String.compare (longer a.digits (len - la)) (longer b.digits (len - lb))
        | c -> c
      in
      if a.neg then -c else c
  | _ -> Int.compare (class_of a) (class_of b)

(* Rounding keeps the order, so all of the double has to be seen only where the decimal rounds to it. Sixty digits tell it from any
   number of 34. *)
let compare_float d f = match Float.compare (to_float d) f with 0 -> compare d (of_float ~digits:60 f) | c -> c

(* ---- arithmetic ------------------------------------------------------------------ *)

let neg = function
  | Finite f -> Finite { f with neg = not f.neg }
  | Infinity { neg } -> Infinity { neg = not neg }
  | Nan -> Nan

(* the digits as if the exponent were the smaller one [exp] *)
let scaled digits ~from exp = Natural.of_string (longer digits (from - exp))

let add ?precision a b =
  match (a, b) with
  | Nan, _ | _, Nan -> Nan
  | Infinity x, Infinity y -> if x.neg = y.neg then a else Nan
  | Infinity _, _ -> a
  | _, Infinity _ -> b
  (* what every sum begins with *)
  | Finite { digits = "0"; exp; _ }, Finite y when exp >= y.exp && y.digits <> "0" -> make ?precision ~neg:y.neg ~digits:y.digits ~exp:y.exp ()
  | Finite x, Finite y ->
    let exp = Int.min x.exp y.exp in
    let m = scaled x.digits ~from:x.exp exp and n = scaled y.digits ~from:y.exp exp in
    let result neg n = make ?precision ~neg ~digits:(Natural.to_string n) ~exp () in
    if x.neg = y.neg then result x.neg (Natural.add m n)
    else match Natural.compare m n with 0 -> result false Natural.zero | c when c > 0 -> result x.neg (Natural.sub m n) | _ -> result y.neg (Natural.sub n m)

let mul ?precision a b =
  match (a, b) with
  | Nan, _ | _, Nan -> Nan
  | Finite x, Finite y ->
    make ?precision ~neg:(x.neg <> y.neg) ~digits:Natural.(to_string (mul (of_string x.digits) (of_string y.digits))) ~exp:(x.exp + y.exp) ()
  | Infinity { neg }, Finite f | Finite f, Infinity { neg } -> if f.digits = "0" then Nan else Infinity { neg = neg <> f.neg }
  | Infinity x, Infinity y -> Infinity { neg = x.neg <> y.neg }

(* More digits than fit: an exact result gives up zeros until it has the exponent it should have, and any other says by one
   digit more that it is no tie. *)
let rounded ~precision ~neg ~exact ~ideal n exp =
  let digits = Natural.to_string n in
  if exact then let digits, exp = trim_zeros ~until:ideal digits exp in make ~precision ~neg ~digits ~exp ()
  else make ~precision ~neg ~digits:(digits ^ "1") ~exp:(exp - 1) ()

let div ?(precision = digits_kept) a b =
  match (a, b) with
  | Nan, _ | _, Nan | Infinity _, Infinity _ -> Nan
  | Infinity { neg }, Finite f -> Infinity { neg = neg <> f.neg }
  | Finite f, Infinity { neg } -> Finite { neg = neg <> f.neg; digits = "0"; exp = least }
  | Finite x, Finite { digits = "0"; neg; _ } -> if x.digits = "0" then Nan else Infinity { neg = x.neg <> neg }
  | Finite x, Finite y ->
    let neg = x.neg <> y.neg and ideal = x.exp - y.exp in
    if x.digits = "0" then make ~neg ~digits:"0" ~exp:ideal ()
    else
      let more = Int.max 0 (precision + 1 + String.length y.digits - String.length x.digits) in
      let quotient, rest = Natural.(div (of_string (longer x.digits more)) (of_string y.digits)) in
      rounded ~precision ~neg ~exact:(Natural.is_zero rest) ~ideal quotient (ideal - more)

let rem a b =
  match (a, b) with
  | Finite _, Infinity _ -> a
  | Finite x, Finite y when y.digits <> "0" ->
    let exp = Int.min x.exp y.exp in
    let rest = snd (Natural.div (scaled x.digits ~from:x.exp exp) (scaled y.digits ~from:y.exp exp)) in
    make ~precision:max_int ~neg:x.neg ~digits:(Natural.to_string rest) ~exp ()
  | _ -> Nan

let sqrt ?(precision = digits_kept) = function
  | Finite x when x.digits = "0" || not x.neg ->
    let ideal = x.exp asr 1 in
    (* an even exponent, and digits for twice the precision *)
    let more = Int.max 0 ((2 * precision) + 1 - String.length x.digits) in
    let more = if (x.exp - more) land 1 = 0 then more else more + 1 in
    let n = Natural.of_string (longer x.digits more) in
    let root = Natural.sqrt n in
    if Natural.is_zero n then Finite { x with exp = ideal }
    else rounded ~precision ~neg:false ~exact:(Natural.compare (Natural.mul root root) n = 0) ~ideal root ((x.exp - more) asr 1)
  | Infinity { neg = false } as d -> d
  | _ -> Nan
