type t = Finite of { neg : bool; digits : string; exp : int } | Infinity of { neg : bool } | Nan

let precision = 34
let zero = Finite { neg = false; digits = "0"; exp = 0 }

let strip s =
  let n = String.length s in
  let rec first i = if i < n - 1 && s.[i] = '0' then first (i + 1) else i in
  if n = 0 then "0" else match first 0 with 0 -> s | i -> String.sub s i (n - i)

let digit s i = Char.code s.[i] - 48
let zeros n = String.make n '0'

let succ_digits s =
  let b = Bytes.of_string s in
  let rec go i =
    if i < 0 then "1" ^ Bytes.to_string b
    else if Bytes.get b i = '9' then (
      Bytes.set b i '0';
      go (i - 1))
    else (
      Bytes.set b i (Char.chr (Char.code (Bytes.get b i) + 1));
      Bytes.to_string b)
  in
  go (Bytes.length b - 1)

(* drops the last [n] digits *)
let shorten mode ~neg s n =
  let len = String.length s in
  let kept, rest = if n >= len then ("0", zeros (n - len) ^ s) else (String.sub s 0 (len - n), String.sub s (len - n) n) in
  let inexact = String.exists (fun c -> c <> '0') rest in
  let up =
    match mode with
    | `Down -> false
    | `Floor -> neg && inexact
    | `Ceil -> (not neg) && inexact
    | `Even -> (
      match Stdlib.compare (digit rest 0) 5 with
      | 0 -> String.exists (fun c -> c <> '0') (String.sub rest 1 (n - 1)) || digit kept (String.length kept - 1) land 1 = 1
      | c -> c > 0)
  in
  if up then succ_digits kept else kept

let make ~neg ~digits ~exp =
  let digits = strip digits in
  let extra = String.length digits - precision in
  if extra <= 0 then Finite { neg; digits; exp }
  else
    let digits = shorten `Even ~neg digits extra in
    if String.length digits > precision then Finite { neg; digits = String.sub digits 0 precision; exp = exp + extra + 1 }
    else Finite { neg; digits; exp = exp + extra }

(* [finish] makes a number of the digits that were read *)
let read finish s =
  let n = String.length s in
  let neg = n > 0 && s.[0] = '-' in
  let from = if n > 0 && (s.[0] = '-' || s.[0] = '+') then 1 else 0 in
  match String.lowercase_ascii (String.sub s from (n - from)) with
  | "inf" | "infinity" -> Some (Infinity { neg })
  | "nan" -> Some Nan
  | body -> (
    let mantissa, exp =
      match String.index_opt body 'e' with
      | None -> (body, Some 0)
      | Some i ->
        let e = String.sub body (i + 1) (String.length body - i - 1) in
        let e = if String.starts_with ~prefix:"+" e then String.sub e 1 (String.length e - 1) else e in
        (String.sub body 0 i, int_of_string_opt e)
    in
    let whole, part =
      match String.index_opt mantissa '.' with
      | None -> (mantissa, "")
      | Some i -> (String.sub mantissa 0 i, String.sub mantissa (i + 1) (String.length mantissa - i - 1))
    in
    let digits = whole ^ part in
    match exp with
    | Some exp when digits <> "" && String.for_all (fun c -> c >= '0' && c <= '9') digits ->
      Some (finish ~neg ~digits ~exp:(exp - String.length part))
    | _ -> None)

let of_string s = read make s

let to_string = function
  | Nan -> "NaN"
  | Infinity { neg } -> if neg then "-Infinity" else "Infinity"
  | Finite { neg; digits; exp } ->
    let len = String.length digits in
    let adjusted = exp + len - 1 in
    let body =
      if exp = 0 then digits
      else if exp < 0 && adjusted >= -6 then
        if len > -exp then String.sub digits 0 (len + exp) ^ "." ^ String.sub digits (len + exp) (-exp)
        else "0." ^ zeros (-exp - len) ^ digits
      else
        let part = if len = 1 then digits else String.sub digits 0 1 ^ "." ^ String.sub digits 1 (len - 1) in
        part ^ (if adjusted >= 0 then "E+" else "E") ^ string_of_int adjusted
    in
    if neg then "-" ^ body else body

let of_int64 n =
  let s = Int64.to_string n in
  if n < 0L then Finite { neg = true; digits = String.sub s 1 (String.length s - 1); exp = 0 }
  else Finite { neg = false; digits = s; exp = 0 }

let is_zero digits = String.for_all (fun c -> c = '0') digits

(* 1.500 is 15 × 10^-1 *)
let trim_zeros ?(until = max_int) digits exp =
  let rec go n exp = if n > 1 && digits.[n - 1] = '0' && exp < until then go (n - 1) (exp + 1) else (n, exp) in
  let n, exp = go (String.length digits) exp in
  (String.sub digits 0 n, exp)

let of_float ?(digits = 15) f =
  if Float.is_nan f then Nan
  else if Float.is_integer f && Float.abs f < 1e15 then of_int64 (Int64.of_float f)
  else if not (Float.is_finite f) then Infinity { neg = f < 0. }
  else
    match of_string (Printf.sprintf "%.*e" (digits - 1) f) with
    | Some (Finite { neg; digits; exp }) ->
      let digits, exp = trim_zeros digits exp in
      Finite { neg; digits; exp }
    | _ -> Nan

let to_float = function
  | Nan -> Float.nan
  | Infinity { neg } -> if neg then Float.neg_infinity else Float.infinity
  | Finite _ as d -> float_of_string (to_string d)

(* 0.1 is a little more than a tenth. Sixty digits of a double tell it from any number of 34. *)
let in_full f =
  if not (Float.is_finite f) then of_float f
  else Option.get (read (fun ~neg ~digits ~exp -> Finite { neg; digits = strip digits; exp }) (Printf.sprintf "%.59e" f))

let compare_digits a b =
  match Int.compare (String.length a) (String.length b) with 0 -> String.compare a b | c -> c

let compare a b =
  let class_of = function Nan -> 0 | Infinity { neg = true } -> 1 | Finite _ -> 2 | Infinity { neg = false } -> 3 in
  match (a, b) with
  | Finite a, Finite b -> (
    match (is_zero a.digits, is_zero b.digits) with
    | true, true -> 0
    | true, false -> if b.neg then 1 else -1
    | false, true -> if a.neg then -1 else 1
    | false, false ->
      if a.neg <> b.neg then if a.neg then -1 else 1
      else
        let la = String.length a.digits and lb = String.length b.digits in
        let c =
          match Int.compare (a.exp + la) (b.exp + lb) with
          | 0 ->
            let len = max la lb in
            String.compare (a.digits ^ zeros (len - la)) (b.digits ^ zeros (len - lb))
          | c -> c
        in
        if a.neg then -c else c)
  | _ -> Int.compare (class_of a) (class_of b)

(* rounding keeps the order, so the double has to be seen in full only where the decimal rounds to it *)
let compare_float d f = match Float.compare (to_float d) f with 0 -> compare d (in_full f) | c -> c

let add_digits a b =
  let len = max (String.length a) (String.length b) in
  let a = zeros (len - String.length a) ^ a and b = zeros (len - String.length b) ^ b in
  let out = Bytes.make (len + 1) '0' in
  let carry = ref 0 in
  for i = len - 1 downto 0 do
    let n = digit a i + digit b i + !carry in
    Bytes.set out (i + 1) (Char.chr (48 + (n mod 10)));
    carry := n / 10
  done;
  Bytes.set out 0 (Char.chr (48 + !carry));
  strip (Bytes.to_string out)

(* a >= b *)
let sub_digits a b =
  let len = String.length a in
  let b = zeros (len - String.length b) ^ b in
  let out = Bytes.make len '0' in
  let borrow = ref 0 in
  for i = len - 1 downto 0 do
    let n = digit a i - digit b i - !borrow in
    borrow := if n < 0 then 1 else 0;
    Bytes.set out i (Char.chr (48 + if n < 0 then n + 10 else n))
  done;
  strip (Bytes.to_string out)

let neg = function
  | Finite f -> Finite { f with neg = not f.neg }
  | Infinity { neg } -> Infinity { neg = not neg }
  | Nan -> Nan

let rec add a b =
  match (a, b) with
  | Nan, _ | _, Nan -> Nan
  | Infinity a, Infinity b -> if a.neg = b.neg then Infinity a else Nan
  | (Infinity _ as i), _ | _, (Infinity _ as i) -> i
  | Finite x, Finite y ->
    if x.exp < y.exp then add b a
    else if is_zero x.digits then make ~neg:y.neg ~digits:y.digits ~exp:y.exp
    else
      (* past twice the precision the smaller one cannot be seen *)
      let shift = min (x.exp - y.exp) (2 * precision) in
      let xs = strip (x.digits ^ zeros shift) and exp = x.exp - shift in
      let ys = if x.exp - y.exp > shift then "0" else y.digits in
      if x.neg = y.neg then make ~neg:x.neg ~digits:(add_digits xs ys) ~exp
      else
        match compare_digits xs ys with
        | 0 -> Finite { neg = false; digits = "0"; exp }
        | c when c > 0 -> make ~neg:x.neg ~digits:(sub_digits xs ys) ~exp
        | _ -> make ~neg:y.neg ~digits:(sub_digits ys xs) ~exp

let mul_digits a b =
  let la = String.length a and lb = String.length b in
  let out = Array.make (la + lb) 0 in
  for i = la - 1 downto 0 do
    for j = lb - 1 downto 0 do
      let n = (digit a i * digit b j) + out.(i + j + 1) in
      out.(i + j + 1) <- n mod 10;
      out.(i + j) <- out.(i + j) + (n / 10)
    done
  done;
  strip (String.init (la + lb) (fun i -> Char.chr (48 + out.(i))))

let mul a b =
  match (a, b) with
  | Nan, _ | _, Nan -> Nan
  | Finite a, Finite b -> make ~neg:(a.neg <> b.neg) ~digits:(mul_digits a.digits b.digits) ~exp:(a.exp + b.exp)
  | Infinity { neg }, Finite f | Finite f, Infinity { neg } -> if is_zero f.digits then Nan else Infinity { neg = neg <> f.neg }
  | Infinity a, Infinity b -> Infinity { neg = a.neg <> b.neg }

(* as at school: the quotient and what is left *)
let divide n by =
  let quotient = Buffer.create (String.length n) and rest = ref "0" in
  String.iter
    (fun c ->
      let r = ref (strip (!rest ^ String.make 1 c)) and q = ref 0 in
      while compare_digits !r by >= 0 do
        r := sub_digits !r by;
        incr q
      done;
      rest := !r;
      Buffer.add_char quotient (Char.chr (48 + !q)))
    n;
  (strip (Buffer.contents quotient), !rest)

let div a b =
  match (a, b) with
  | Nan, _ | _, Nan | Infinity _, Infinity _ -> Nan
  | Infinity { neg }, Finite f -> Infinity { neg = neg <> f.neg }
  | Finite f, Infinity { neg } -> Finite { neg = neg <> f.neg; digits = "0"; exp = 0 }
  | Finite x, Finite y ->
    let neg = x.neg <> y.neg in
    if is_zero y.digits then if is_zero x.digits then Nan else Infinity { neg }
    else if is_zero x.digits then Finite { neg; digits = "0"; exp = x.exp - y.exp }
    else
      let shift = precision + 1 + String.length y.digits in
      let digits, rest = divide (x.digits ^ zeros shift) y.digits in
      let ideal = x.exp - y.exp in
      let exp = ideal - shift in
      if is_zero rest then
        let digits, exp = trim_zeros ~until:ideal digits exp in
        make ~neg ~digits ~exp
      else make ~neg ~digits:(digits ^ "1") ~exp:(exp - 1)

let rem a b =
  match (a, b) with
  | Nan, _ | _, Nan | Infinity _, _ -> Nan
  | Finite _, Infinity _ -> a
  | Finite x, Finite y ->
    if is_zero y.digits then Nan
    else
      let exp = min x.exp y.exp in
      let whole digits e = strip (digits ^ zeros (e - exp)) in
      Finite { neg = x.neg; digits = snd (divide (whole x.digits x.exp) (whole y.digits y.exp)); exp }

let round mode ~places = function
  | Finite { neg; digits; exp } when exp < -places ->
    Finite { neg; digits = shorten mode ~neg digits (-places - exp); exp = -places }
  | Finite { neg; digits; exp } when places < 0 && exp < 0 -> Finite { neg; digits; exp }
  | d -> d

let to_int64 d =
  match round `Down ~places:0 d with
  | Finite { neg; digits; exp } as whole when compare whole d = 0 ->
    if is_zero digits then Some 0L
    else if String.length digits + exp > 19 then None
    else Int64.of_string_opt ((if neg then "-" else "") ^ digits ^ zeros exp)
  | _ -> None
