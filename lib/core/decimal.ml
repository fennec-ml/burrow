type t = Finite of { neg : bool; digits : string; exp : int } | Infinity of { neg : bool } | Nan

let digits_kept = 34
let least = -6176 and most = 6111
let zero = Finite { neg = false; digits = "0"; exp = 0 }
let zeros n = String.make n '0'
let is_zero digits = String.for_all (fun c -> c = '0') digits

let strip s =
  let n = String.length s in
  let rec first i = if i < n - 1 && s.[i] = '0' then first (i + 1) else i in
  if n = 0 then "0" else match first 0 with 0 -> s | i -> String.sub s i (n - i)

(* without the last [n] digits *)
let shorten mode ~neg s n =
  let len = String.length s in
  let kept = if n < len then String.sub s 0 (len - n) else "0" in
  let nothing_after i = let from = max 0 (len - n + i) in is_zero (String.sub s from (len - from)) in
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

let make ?(precision = digits_kept) ~neg ~digits ~exp () =
  let digits = strip digits in
  let extra = max (String.length digits - precision) (least - exp) in
  let digits, exp = if extra > 0 then (shorten `Even ~neg digits extra, exp + extra) else (digits, exp) in
  (* 99…9 rounds up to a digit more, which is a zero *)
  let digits, exp = if String.length digits > precision then (String.sub digits 0 precision, exp + 1) else (digits, exp) in
  if exp <= most then Finite { neg; digits; exp }
  else if digits = "0" then Finite { neg; digits; exp = most }
  else if String.length digits + exp - most <= precision then Finite { neg; digits = digits ^ zeros (exp - most); exp = most }
  else Infinity { neg }

(* ---- as text ----------------------------------------------------------------- *)

let of_string s =
  let n = String.length s in
  let is i chars = i < n && String.contains chars s.[i] in
  let rec digits i = if is i "0123456789" then digits (i + 1) else i in
  let neg = is 0 "-" in
  let first = if is 0 "+-" then 1 else 0 in
  match String.lowercase_ascii (String.sub s first (n - first)) with
  | "inf" | "infinity" -> Some (Infinity { neg })
  | "nan" -> Some Nan
  | _ ->
    let point = digits first in
    let last = if is point "." then digits (point + 1) else point in
    let part = String.sub s (min last (point + 1)) (max 0 (last - point - 1)) in
    let all = String.sub s first (point - first) ^ part in
    let power = if is last "eE" then if is (last + 1) "+-" then last + 2 else last + 1 else last in
    let finish = if power > last then digits power else last in
    if all = "" || finish < n || (power > last && finish = power) then None
    else
      let exp = if power = last then 0 else if finish - power > 9 then 999_999_999 else int_of_string (String.sub s power (finish - power)) in
      let exp = (if is (last + 1) "-" && power > last then -exp else exp) - String.length part in
      (* one that is out of reach is none *)
      let kept = make ~neg ~digits:all ~exp () in
      let dropped = min (String.length all) (max 0 (least - exp)) in
      let lost = not (is_zero (String.sub all (String.length all - dropped) dropped)) in
      (match kept with Finite _ when not lost -> Some kept | _ -> None)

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
  let s = Int64.to_string n in
  if n < 0L then Finite { neg = true; digits = String.sub s 1 (String.length s - 1); exp = 0 } else Finite { neg = false; digits = s; exp = 0 }

(* 1.500 is 15 × 10^-1 *)
let trim_zeros ?(until = max_int) digits exp =
  let rec go n exp = if n > 1 && digits.[n - 1] = '0' && exp < until then go (n - 1) (exp + 1) else (n, exp) in
  let n, exp = go (String.length digits) exp in
  (String.sub digits 0 n, exp)

(* Sixty digits tell a double from every number of 34, and show whether it goes on behind those. *)
let in_full f =
  if Float.is_nan f then Nan
  else
    let neg = Float.sign_bit f in
    if not (Float.is_finite f) then Infinity { neg }
    else if f = 0. then Finite { neg; digits = "0"; exp = 0 }
    else
      let s = Printf.sprintf "%.59e" (Float.abs f) in
      Finite { neg; digits = String.sub s 0 1 ^ String.sub s 2 59; exp = int_of_string (String.sub s 62 (String.length s - 62)) - 59 }

(* only a number that ends before the digits that are kept is written without zeros *)
let of_float ?digits:(wanted = 15) f =
  match in_full f with
  | Finite { neg; digits; exp } when digits <> "0" ->
    let shorter, its_exp = trim_zeros digits exp in
    if wanted < digits_kept || String.length shorter > wanted then make ~precision:wanted ~neg ~digits ~exp () else Finite { neg; digits = shorter; exp = its_exp }
  | d -> d

let to_float = function
  | Nan -> Float.nan
  | Infinity { neg } -> if neg then Float.neg_infinity else Float.infinity
  | Finite _ as d -> float_of_string (to_string d)

let rescale mode ~places = function
  | Finite { neg; digits; exp } when exp < -places -> Finite { neg; digits = shorten mode ~neg digits (-places - exp); exp = -places }
  | Finite { neg; digits = "0"; _ } -> Finite { neg; digits = "0"; exp = -places }
  | Finite { neg; digits; exp } ->
    let more = max 0 (min (exp + places) (digits_kept - String.length digits)) in
    Finite { neg; digits = digits ^ zeros more; exp = exp - more }
  | d -> d

let whole mode d = match rescale mode ~places:0 d with Finite { exp = 0; _ } as d -> d | _ -> Nan

let to_int64 = function
  | Finite { digits = "0"; _ } -> Some 0L
  | Finite { neg; digits; exp } when String.length digits + exp < 20 ->
    let n = if exp < 0 then shorten `Down ~neg digits (-exp) else digits ^ zeros exp in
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
        | 0 -> let len = max la lb in String.compare (a.digits ^ zeros (len - la)) (b.digits ^ zeros (len - lb))
        | c -> c
      in
      if a.neg then -c else c
  | _ -> Int.compare (class_of a) (class_of b)

(* 0.1 is a little more than a tenth. Rounding keeps the order, so the double has to be seen in full only where the decimal
   rounds to it. *)
let compare_float d f = match Float.compare (to_float d) f with 0 -> compare d (in_full f) | c -> c

(* ---- arithmetic ------------------------------------------------------------------ *)

let neg = function
  | Finite f -> Finite { f with neg = not f.neg }
  | Infinity { neg } -> Infinity { neg = not neg }
  | Nan -> Nan

(* the digits as if the exponent were the smaller one [exp] *)
let scaled digits ~from exp = Natural.of_string (digits ^ zeros (from - exp))

let add ?precision a b =
  match (a, b) with
  | Nan, _ | _, Nan -> Nan
  | Infinity x, Infinity y -> if x.neg = y.neg then a else Nan
  | Infinity _, _ -> a
  | _, Infinity _ -> b
  | Finite x, Finite y ->
    let exp = min x.exp y.exp in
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
      let more = max 0 (precision + 1 + String.length y.digits - String.length x.digits) in
      let quotient, rest = Natural.(div (of_string (x.digits ^ zeros more)) (of_string y.digits)) in
      rounded ~precision ~neg ~exact:(Natural.is_zero rest) ~ideal quotient (ideal - more)

let rem a b =
  match (a, b) with
  | Finite _, Infinity _ -> a
  | Finite x, Finite y when y.digits <> "0" ->
    let exp = min x.exp y.exp in
    let rest = snd (Natural.div (scaled x.digits ~from:x.exp exp) (scaled y.digits ~from:y.exp exp)) in
    make ~precision:max_int ~neg:x.neg ~digits:(Natural.to_string rest) ~exp ()
  | _ -> Nan

let sqrt ?(precision = digits_kept) = function
  | Finite x when x.digits = "0" || not x.neg ->
    let ideal = x.exp asr 1 in
    (* an even exponent, and digits for twice the precision *)
    let more = max 0 ((2 * precision) + 1 - String.length x.digits) in
    let more = if (x.exp - more) land 1 = 0 then more else more + 1 in
    let n = Natural.of_string (x.digits ^ zeros more) in
    let root = Natural.sqrt n in
    if Natural.is_zero n then Finite { x with exp = ideal }
    else rounded ~precision ~neg:false ~exact:(Natural.compare (Natural.mul root root) n = 0) ~ideal root ((x.exp - more) asr 1)
  | Infinity { neg = false } as d -> d
  | _ -> Nan
