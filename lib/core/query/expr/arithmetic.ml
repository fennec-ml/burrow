open Refused
open Term

let float f = Bson.Float f
let is_decimal = function Bson.Decimal128 _ -> true | _ -> false
let numeric code op v = if not (Num.is_number v) then needs code op "a number" v

(* ---- sums and products ---------------------------------------------------------- *)

let too_far op = refuse 15 "%s gives a date that is out of range" op

(* what is added to a date, in whole milliseconds *)
let milliseconds op v =
  match (v : Bson.t) with
  | Float f when Float.abs f < 9223372036854775808. -> Int64.of_float (Float.round f)
  | Float _ -> too_far op
  | Decimal128 _ -> ( match Decimal.(to_int64 (rescale `Even ~places:0 (Bson.decimal v))) with Some n -> n | None -> too_far op)
  | v -> Num.long v

let moved op ms by = match Num.plus (Int64 ms) (Int64 by) with Int64 ms -> Bson.Date ms | _ -> too_far op

let add op (a : Bson.t) (b : Bson.t) =
  match (a, b) with
  | Date _, Date _ -> refuse 16612 "%s takes only one date" op
  | Date ms, n | n, Date ms -> moved op ms (milliseconds op n)
  | _ -> Num.plus a b

let sum op env terms =
  let rec go total ints = function
    | [] -> ( match total with Bson.Int64 n when ints -> Num.of_int64 n | total -> total)
    | t :: rest -> (
      match value env t with
      | v when nothing v -> Null
      | (Int _ | Int64 _ | Float _ | Decimal128 _ | Date _) as v ->
        go (add op total v) (ints && match v with Int n -> Bson.is_int32 n | _ -> false) rest
      | v -> needs 14 op "numbers or a date" v)
  in
  go (Bson.Int 0) true terms

(* As long as there are only whole numbers and they fit, the product is exact. With a double among them it is the product of
   all of them as doubles. *)
let product op env terms =
  let rec go exact ints approximate = function
    | [] -> ( match exact with Bson.Int64 n when ints -> Num.of_int64 n | product -> product)
    | t :: rest ->
      let v = value env t in
      if nothing v then Null
      else
        let () = numeric 14 op v in
        let approximate = if is_decimal exact then approximate else approximate *. Num.to_float v in
        let exact = match Num.times exact v with Float _ -> float approximate | n -> n in
        go exact (ints && match v with Int n -> Bson.is_int32 n | _ -> false) approximate rest
  in
  go (Bson.Int 1) true 1. terms

let subtract op (a : Bson.t) (b : Bson.t) =
  match (a, b) with
  | Date a, Date b -> Bson.Int64 (Int64.sub a b)
  | Date ms, n when Num.is_number n -> moved op ms (Int64.neg (milliseconds op n))
  | a, b when Num.is_number a && Num.is_number b -> Num.minus a b
  | _ -> refuse 14 "%s takes no %s from %s" op (kind b) (kind a)

let divide op a b =
  numeric 14 op a;
  numeric 14 op b;
  if not (truthy b) then refuse 2 "can't %s by zero" op;
  Num.over a b

let modulo op a b =
  numeric 16611 op a;
  numeric 16611 op b;
  if not (truthy b) then refuse (if is_decimal a || is_decimal b then 5733415 else 16610) "can't %s by zero" op;
  Num.rem a b

(* ---- rounding -------------------------------------------------------------------------- *)

let of_type_of (v : Bson.t) n = match v with Int m when Bson.is_int32 m -> Num.of_int64 n | _ -> Bson.Int64 n

let abs op (v : Bson.t) =
  numeric 28765 op v;
  match v with
  | Float f -> float (Float.abs f)
  | Decimal128 s -> Decimal128 (if String.starts_with ~prefix:"-" s then String.sub s 1 (String.length s - 1) else s)
  | v ->
    let n = Num.long v in
    if n = Int64.min_int then needs 28680 op "a number that has a positive one" v else of_type_of v (Int64.abs n)

let whole mode floats op (v : Bson.t) =
  numeric 28765 op v;
  match v with
  | Float f -> float (floats f)
  | Decimal128 _ -> Num.of_decimal (Decimal.whole mode (Bson.decimal v))
  | v -> v

let half_even f =
  let r = Float.round f in
  if Float.abs (f -. Float.trunc f) = 0.5 then 2. *. Float.round (f /. 2.) else r

let rec power_of_ten n = if n = 0 then 1. else 10. *. power_of_ten (n - 1)

(* All digits of a double count: 2.675 is a little less than that. Times a power of ten it is wrong by less than a thousandth, which
   seldom matters: then the double nearest to the decimal is their quotient, both being exact. *)
let round_float mode floats f places =
  let unit = if places > 0 && places <= 20 then power_of_ten places else nan in
  let scaled = f *. unit in
  if Float.abs scaled < 1e12 && floats (scaled -. 0.001) = floats (scaled +. 0.001) then floats scaled /. unit
  else Decimal.(to_float (rescale mode ~places (of_float ~digits:34 f)))

let round_to mode floats op (v : Bson.t) places =
  let rounded d = Decimal.rescale mode ~places d in
  match v with
  | Float f -> float (if places = 0 || not (Float.is_finite f) then floats f else round_float mode floats f places)
  | Decimal128 _ -> Num.of_decimal (rounded (Bson.decimal v))
  | v when places >= 0 -> v
  | v -> (
    match Decimal.to_int64 (rounded (Bson.decimal v)) with
    | Some n -> of_type_of v n
    | None -> needs 51080 op "a long that is one afterwards" v)

let rounding mode floats c =
  let places v =
    let wrong code = needs code c.op "-20 to 100 places" v in
    match (Num.to_int32 v, v) with
    | Some n, _ -> if n >= -20 && n <= 100 then n else wrong 51083
    | None, Float _ when Num.to_long v = None -> wrong 31109
    | None, _ -> wrong (if Num.is_number v then 51082 else 16004)
  in
  let terms = between 1 2 c in
  let number = List.hd terms and to_places = Option.value ~default:(Constant (Int 0)) (List.nth_opt terms 1) in
  combine c terms (fun env ->
      let v = value env number in
      if nothing v then Null
      else (
        numeric 51081 c.op v;
        let p = value env to_places in
        if nothing p then Null else round_to mode floats c.op v (places p)))

(* ---- powers and logarithms ----------------------------------------------------------------- *)

(* a function of doubles, and the same of decimals *)
let real ?(code = 28765) floats decimals op v =
  numeric code op v;
  if is_decimal v then Num.of_decimal (decimals (Bson.decimal v)) else float (floats (Num.to_float v))

let square_root op v =
  if is_decimal v && Bson.compare v (Float neg_infinity) >= 0 && Bson.compare v (Int 0) < 0 || Num.to_float v < 0. then
    needs 28714 op "a number that is not negative" v
  else real sqrt Decimal.sqrt op v

let positive code op v = if Num.to_float v <= 0. then needs code op "a positive number" v

(* What has no logarithm as a decimal is judged as a double. *)
let logarithm code floats decimals op v =
  numeric 28765 op v;
  if is_decimal v && Bson.compare v (Int 0) > 0 then Num.of_decimal (decimals (Bson.decimal v))
  else (
    positive code op v;
    float (floats (Num.to_float v)))

let log op a b =
  numeric 28756 op a;
  numeric 28757 op b;
  let is_positive v = Bson.compare v (Int 0) > 0 in
  if (is_decimal a || is_decimal b) && is_positive a && is_positive b && Bson.compare b (Int 1) <> 0 then
    Num.(of_decimal Decimal_math.(Decimal.div (ln (to_decimal a)) (ln (to_decimal b))))
  else (
    positive 28758 op a;
    positive 28759 op b;
    let base = Num.to_float b in
    if base = 1. then needs 28759 op "a base other than 1" b;
    float (Stdlib.log (Num.to_float a) /. Stdlib.log base))

(* [None] when it does not fit *)
let rec whole_power base n =
  let is_even = Int64.logand n 1L = 0L in
  let times a b = Option.bind a (fun a -> match Num.times (Int64 a) (Int64 b) with Int64 n -> Some n | _ -> None) in
  if n = 0L then Some 1L
  else if n = 1L || base = 0L || base = 1L then Some base
  else if base = -1L then Some (if is_even then 1L else -1L)
  else if n < 0L || n > 62L then None
  else
    let half = whole_power base (Int64.div n 2L) in
    let square = Option.bind half (times half) in
    if is_even then square else times square base

let pow op (a : Bson.t) (b : Bson.t) =
  numeric 28762 op a;
  numeric 28763 op b;
  let zero_and below_zero = if below_zero && not (truthy a) then needs 28764 op "a positive exponent for 0" b in
  if is_decimal a || is_decimal b then (
    let power = Num.to_decimal b in
    zero_and (match power with Finite { neg; _ } | Infinity { neg } -> neg | Nan -> false);
    Num.(of_decimal (Decimal_math.pow (to_decimal a) power)))
  else
    let () = zero_and (Num.to_float b < 0.) in
    let power () = Float.pow (Num.to_float a) (Num.to_float b) in
    if Num.is_whole a && Num.is_whole b then
      match whole_power (Num.long a) (Num.long b) with
      | Some n -> ( match b with Int _ -> of_type_of a n | _ -> Int64 n)
      | None -> float (power ())
    else float (power ())

(* ---- trigonometry ----------------------------------------------------------------------------- *)

let within low high v = Bson.compare v (Float low) >= 0 && Bson.compare v (Float high) <= 0
let is_finite v = not (within infinity infinity v || within neg_infinity neg_infinity v)

let limited allowed range floats decimals op v =
  if Num.is_number v && not (allowed v || Float.is_nan (Num.to_float v)) then needs 50989 op range v else real floats decimals op v

let angle floats = limited is_finite "a finite number" floats
let up_to_one floats = limited (within (-1.) 1.) "a number from -1 to 1" floats

(* the second is not computed if the first is null *)
let atan2 c =
  let a, b = two c in
  let number code t env =
    let v = value env t in
    if nothing v then raise_notrace Exit;
    numeric code c.op v;
    v
  in
  combine c [ a; b ] (fun env ->
      match let a = number 51044 a env in (a, number 51045 b env) with
      | a, b when is_decimal a || is_decimal b -> Num.(of_decimal (Decimal_math.atan2 (to_decimal a) (to_decimal b)))
      | a, b -> float (Float.atan2 (Num.to_float a) (Num.to_float b))
      | exception Exit -> Null)

let ratio text = Decimal.mul (Option.get (Decimal.of_string text))
let to_radians = ratio "0.01745329251994329576923690768488613"
let to_degrees = ratio "57.29577951308232087679815481410517"

(* alone among the operators of one argument it takes no list *)
let sigmoid c =
  let of_number = real ~code:14 (fun x -> 1. /. (1. +. Stdlib.exp (-.x))) Decimal_math.sigmoid c.op in
  (match c.arg with Array _ -> needs 14 c.op "a number" c.arg | _ -> ());
  map c (fun v -> if nothing v then Bson.Null else of_number v) (build c c.arg)

(* ---- bits ---------------------------------------------------------------------------------------- *)

let bits f start op env terms =
  let rec go bits kind_of = function
    | [] -> of_type_of kind_of bits
    | t :: rest -> (
      match value env t with
      | v when nothing v -> Bson.Null
      | v when Num.is_whole v -> go (f bits (Num.long v)) (match v with Int n when Bson.is_int32 n -> kind_of | _ -> v) rest
      | v -> needs 14 op "ints or longs" v)
  in
  go start (Int 0) terms

let bit_not op v =
  numeric 28765 op v;
  if Num.is_whole v then of_type_of v (Int64.lognot (Num.long v)) else needs 14 op "an int or a long" v

let find : string -> (call -> t) option = function
  | "$add" -> Some (nary From_the_left sum)
  | "$multiply" -> Some (nary From_the_left product)
  | "$subtract" -> Some (binary_or_null subtract)
  | "$divide" -> Some (binary_or_null divide)
  | "$mod" -> Some (binary_or_null modulo)
  | "$abs" -> Some (unary_or_null abs)
  | "$ceil" -> Some (unary_or_null (whole `Ceil ceil))
  | "$floor" -> Some (unary_or_null (whole `Floor floor))
  | "$round" -> Some (rounding `Even half_even)
  | "$trunc" -> Some (rounding `Down Float.trunc)
  | "$sqrt" -> Some (unary_or_null square_root)
  | "$exp" -> Some (unary_or_null (real exp Decimal_math.exp))
  | "$ln" -> Some (unary_or_null (logarithm 28766 Stdlib.log Decimal_math.ln))
  | "$log10" -> Some (unary_or_null (logarithm 28761 log10 Decimal_math.log10))
  | "$log" -> Some (binary_or_null log)
  | "$pow" -> Some (binary_or_null pow)
  | "$sigmoid" -> Some sigmoid
  | "$sin" -> Some (unary_or_null (angle sin Decimal_math.sin))
  | "$cos" -> Some (unary_or_null (angle cos Decimal_math.cos))
  | "$tan" -> Some (unary_or_null (angle tan Decimal_math.tan))
  | "$asin" -> Some (unary_or_null (up_to_one asin Decimal_math.asin))
  | "$acos" -> Some (unary_or_null (up_to_one acos Decimal_math.acos))
  | "$atan" -> Some (unary_or_null (real atan Decimal_math.atan))
  | "$atan2" -> Some atan2
  | "$sinh" -> Some (unary_or_null (real sinh Decimal_math.sinh))
  | "$cosh" -> Some (unary_or_null (real cosh Decimal_math.cosh))
  | "$tanh" -> Some (unary_or_null (real tanh Decimal_math.tanh))
  | "$asinh" -> Some (unary_or_null (real Float.asinh Decimal_math.asinh))
  | "$acosh" -> Some (unary_or_null (limited (within 1. infinity) "a number from 1" Float.acosh Decimal_math.acosh))
  | "$atanh" -> Some (unary_or_null (up_to_one Float.atanh Decimal_math.atanh))
  | "$degreesToRadians" -> Some (unary_or_null (real (fun x -> x *. (Float.pi /. 180.)) to_radians))
  | "$radiansToDegrees" -> Some (unary_or_null (real (fun x -> x *. (180. /. Float.pi)) to_degrees))
  | "$bitAnd" -> Some (nary In_any_order (bits Int64.logand (-1L)))
  | "$bitOr" -> Some (nary In_any_order (bits Int64.logor 0L))
  | "$bitXor" -> Some (nary In_any_order (bits Int64.logxor 0L))
  | "$bitNot" -> Some (unary_or_null bit_not)
  | _ -> None
