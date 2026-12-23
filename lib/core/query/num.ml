open Bson

let is_number v = type_rank v = 2
let is_nan = function Float f -> Float.is_nan f | Decimal128 "NaN" -> true | _ -> false
let fits n = n >= -2147483648L && n <= 2147483647L
let of_int64 n = if fits n then Int (Int64.to_int n) else Int64 n
let small = function Int n -> is_int32 n | _ -> false
let long = function Int n -> Int64.of_int n | Int64 n -> n | _ -> 0L
let number v = Option.value ~default:Float.nan (as_float v)

let to_decimal = function Float f -> Decimal.of_float f | v -> decimal v
let of_decimal d = Decimal128 (Decimal.to_string d)

let arithmetic ints floats decimals a b =
  match (a, b) with
  | (Decimal128 _, _ | _, Decimal128 _) -> Some (of_decimal (decimals (to_decimal a) (to_decimal b)))
  | (Float _, _ | _, Float _) -> Some (Float (floats (number a) (number b)))
  | _ -> Option.map (fun n -> if small a && small b then of_int64 n else Int64 n) (ints (long a) (long b))

let add_long a b =
  let r = Int64.add a b in
  if Int64.logand (Int64.logxor a r) (Int64.logxor b r) < 0L then None else Some r

let sub_long a b =
  let r = Int64.sub a b in
  if Int64.logand (Int64.logxor a b) (Int64.logxor a r) < 0L then None else Some r

let mul_long a b =
  if a = 0L || b = 0L then Some 0L
  else
    let r = Int64.mul a b in
    if (a = -1L && b = Int64.min_int) || (b = -1L && a = Int64.min_int) || Int64.div r b <> a then None else Some r

let add = arithmetic add_long ( +. ) Decimal.add
let sub = arithmetic sub_long ( -. ) (fun a b -> Decimal.add a (Decimal.neg b))
let mul = arithmetic mul_long ( *. ) Decimal.mul

let to_int64 = function
  | Int n -> Some (Int64.of_int n)
  | Int64 n -> Some n
  | Float f when Float.is_integer f && f >= -9223372036854775808. && f < 9223372036854775808. -> Some (Int64.of_float f)
  | Decimal128 _ as v -> Decimal.to_int64 (decimal v)
  | _ -> None

let float_to_string f =
  if Float.is_nan f then "NaN"
  else if not (Float.is_finite f) then if f > 0. then "Infinity" else "-Infinity"
  else
    let rec go digits =
      let s = Printf.sprintf "%.*g" digits f in
      if digits >= 17 || float_of_string s = f then s else go (digits + 1)
    in
    go 15

(* where a long overflows, a double *)
let always op floats a b = match op a b with Some v -> v | None -> Float (floats (number a) (number b))
let plus = always add ( +. )
let minus = always sub ( -. )
let times = always mul ( *. )

let over a b =
  match (a, b) with
  | Decimal128 _, _ | _, Decimal128 _ -> of_decimal (Decimal.div (to_decimal a) (to_decimal b))
  | _ -> Float (number a /. number b)

let to_long v =
  let even f = let r = Float.round f in if Float.abs (r -. f) = 0.5 then 2. *. Float.round (f /. 2.) else r in
  match (v, as_float v) with
  | (Int _ | Int64 _), _ -> Some (long v)
  | Decimal128 _, Some f -> to_int64 (Float (even f))
  | _, Some f -> to_int64 (Float (Float.trunc f))
  | _, None -> None

let clamp n = Int64.to_int (Int64.max (Int64.of_int min_int) (Int64.min (Int64.of_int max_int) n))
