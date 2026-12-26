open Bson

let is_number = function Int _ | Int64 _ | Float _ | Decimal128 _ -> true | _ -> false
let is_nan = function Float f -> Float.is_nan f | Decimal128 "NaN" -> true | _ -> false
let is_whole = function Int _ | Int64 _ -> true | _ -> false
let of_int64 n = if n >= -2147483648L && n <= 2147483647L then Int (Int64.to_int n) else Int64 n
let long = function Int n -> Int64.of_int n | Int64 n -> n | _ -> 0L
let to_float v = match v with Float f -> f | Int n -> float_of_int n | v -> Option.value ~default:Float.nan (as_float v)
let to_decimal = function Float f -> Decimal.of_float f | v -> Bson.decimal v
let of_decimal d = Decimal128 (Decimal.to_string d)

let small a b n = is_int32 a && is_int32 b && is_int32 n

(* in the wider of the two kinds *)
let widened longs floats decimals a b =
  match (a, b) with
  | Decimal128 _, _ | _, Decimal128 _ -> of_decimal (decimals (to_decimal a) (to_decimal b))
  | Float _, _ | _, Float _ -> Float (floats (to_float a) (to_float b))
  | _ -> (
    match (longs (long a) (long b), a, b) with
    | Some n, Int x, Int y when is_int32 x && is_int32 y -> of_int64 n
    | Some n, _, _ -> Int64 n
    | None, _, _ -> Float (floats (to_float a) (to_float b)))

let add_longs a b =
  let n = Int64.add a b in
  if Int64.logand (Int64.logxor a n) (Int64.logxor b n) < 0L then None else Some n

let sub_longs a b =
  let n = Int64.sub a b in
  if Int64.logand (Int64.logxor a b) (Int64.logxor a n) < 0L then None else Some n

let mul_longs a b =
  if a = 0L || b = 0L then Some 0L
  else
    let n = Int64.mul a b in
    if (a = -1L && b = Int64.min_int) || (b = -1L && a = Int64.min_int) || Int64.div n b <> a then None else Some n

(* The first cases are only faster. The second condition is for JavaScript, whose ints wrap around at 32 bits. *)
let plus a b =
  match (a, b) with
  | Int x, Int y when small x y (x + y) && (x lxor (x + y)) land (y lxor (x + y)) >= 0 -> Int (x + y)
  | Float x, Float y -> Float (x +. y)
  | Int x, Float y -> Float (float_of_int x +. y)
  | Float x, Int y -> Float (x +. float_of_int y)
  | _ -> widened add_longs ( +. ) Decimal.add a b

let minus a b =
  match (a, b) with
  | Int x, Int y when small x y (x - y) && (x lxor y) land (x lxor (x - y)) >= 0 -> Int (x - y)
  | Float x, Float y -> Float (x -. y)
  | Int x, Float y -> Float (float_of_int x -. y)
  | Float x, Int y -> Float (x -. float_of_int y)
  | _ -> widened sub_longs ( -. ) (fun a b -> Decimal.add a (Decimal.neg b)) a b

(* there the least one has no [abs] *)
let short n = n >= -0x8000 && n < 0x8000

let times a b =
  match (a, b) with
  | Int 1, b -> b
  | Int x, Int y when short x && short y -> Int (x * y)
  | Float x, Float y -> Float (x *. y)
  | Int x, Float y -> Float (float_of_int x *. y)
  | Float x, Int y -> Float (x *. float_of_int y)
  | _ -> widened mul_longs ( *. ) Decimal.mul a b

let over a b =
  match (a, b) with
  | Decimal128 _, _ | _, Decimal128 _ -> of_decimal (Decimal.div (to_decimal a) (to_decimal b))
  | _ -> Float (to_float a /. to_float b)

let rem = widened (fun a b -> Some (Int64.rem a b)) Float.rem Decimal.rem
let fitting op a b = match op a b with Float _ when is_whole a && is_whole b -> None | n -> Some n
let add = fitting plus
let mul = fitting times

let to_int64 = function
  | Int n -> Some (Int64.of_int n)
  | Int64 n -> Some n
  | Float f when Float.is_integer f && f >= -9223372036854775808. && f < 9223372036854775808. -> Some (Int64.of_float f)
  | Decimal128 _ as v -> (
    let d = decimal v in
    match Decimal.to_int64 d with Some n when Decimal.compare d (Decimal.of_int64 n) = 0 -> Some n | _ -> None)
  | _ -> None

let to_long = function
  | Float f -> if f >= -9223372036854775808. && f < 9223372036854775808. then Some (Int64.of_float f) else None
  | Decimal128 _ as v -> Decimal.(to_int64 (rescale `Even ~places:0 (decimal v)))
  | v -> if is_whole v then Some (long v) else None

let to_int32 v =
  match v with
  | Int n when is_int32 n -> Some n
  | v -> ( match to_int64 v with Some n when n >= -2147483648L && n <= 2147483647L -> Some (Int64.to_int n) | _ -> None)

let clamp n = Int64.to_int (Int64.max (Int64.of_int min_int) (Int64.min (Int64.of_int max_int) n))

let whole v =
  let cut f =
    if Float.is_nan f then 0 else if f >= float_of_int max_int then max_int else if f <= float_of_int min_int then min_int else int_of_float f
  in
  match v with Int n -> Some n | Int64 n -> Some (clamp n) | v -> Option.map cut (as_float v)

let nearest_int32 v =
  let v : Bson.t = match (v, to_long v) with Decimal128 _, Some n -> Int64 n | _ -> v in
  Option.map (fun n -> max (-0x80000000) (min 0x7fffffff n)) (whole v)

let sum a b = if a > max_int - b then max_int else a + b

let%test_unit "any number becomes the nearest int" =
  let is v expected = Hunt_unit.check_eq (Bson.to_string v) ~expected ~got:(whole v) in
  is (Int64 Int64.max_int) (Some max_int);
  is (Int64 Int64.min_int) (Some min_int);
  is (Float 1e300) (Some max_int);
  is (Float (float_of_int max_int)) (Some max_int);
  is (Float neg_infinity) (Some min_int);
  is (Float nan) (Some 0);
  is (Float (-2.9)) (Some (-2));
  is (Decimal128 "1E+6000") (Some max_int);
  is (Decimal128 "NaN") (Some 0);
  is (String "1") None;
  let near v expected = Hunt_unit.check_eq (Bson.to_string v) ~expected:(Some expected) ~got:(nearest_int32 v) in
  near (Float 2.9) 2;
  near (Float (-1e300)) (-2147483648);
  near (Int64 9000000000L) 2147483647;
  near (Decimal128 "2.9") 3;
  near (Decimal128 "2.5") 2;
  near (Decimal128 "1E+300") 2147483647;
  near (Float nan) 0;
  Hunt_unit.check_eq "a sum" ~expected:7 ~got:(sum 3 4);
  Hunt_unit.check_eq "one that is too large" ~expected:max_int ~got:(sum max_int 1)

let exactly name (v : Bson.t) =
  let no what = Refused.refuse 9 "%s: %s: %s" what name (Bson.to_string v) in
  match (v, to_int64 v) with
  | _, Some n -> n
  | Float f, _ when Float.is_nan f -> no "Expected an integer, but found NaN in"
  | Float f, _ when Float.abs f < 0x1p63 -> no "Expected an integer"
  | _ -> no (if is_number v then "Cannot represent as a 64-bit integer" else "Expected a number in")
