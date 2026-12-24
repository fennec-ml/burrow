(* only floats, so that they lie flat in the record *)
type floats = { mutable sum : float; mutable lost : float; mutable plain : float }

(* The exact sum of the decimals, and how many numbers of each kind there are. Infinities and NaN are only counted, once more, unless they stay. *)
type t = {
  floats : floats;
  mutable exact : Decimal.t;
  mutable ints : int;
  mutable longs : int;
  mutable doubles : int;
  mutable decimals : int;
  mutable infinite : int;
  mutable negative : int;
  mutable nan : int;
}

let floats () = { sum = 0.; lost = 0.; plain = 0. }
let given floats ~ints ~longs ~doubles ~decimals ~exact = { floats; exact; ints; longs; doubles; decimals; infinite = 0; negative = 0; nan = 0 }
let make () = given (floats ()) ~ints:0 ~longs:0 ~doubles:0 ~decimals:0 ~exact:Decimal.zero
let count t = t.ints + t.longs + t.doubles + t.decimals
let is_whole t = t.doubles + t.decimals = 0

(* First what was lost comes to the number, which is taken for the larger of the two, and then both into the sum. Each addition also
   gives what its rounding took. *)
let[@inline] add_float t x =
  let part = x +. t.lost in
  let taken = t.lost -. (part -. x) in
  let whole = t.sum +. part in
  let back = whole -. t.sum in
  t.lost <- taken +. (t.sum -. (whole -. back) +. (part -. back));
  t.sum <- whole;
  t.plain <- t.plain +. x

let two_32 = 4294967296L

(* a double holds only half of its digits *)
let add_long t sign n =
  let high = Int64.mul (Int64.div n two_32) two_32 in
  add_float t (sign *. Int64.to_float (Int64.sub n high));
  add_float t (sign *. Int64.to_float high)

let change_wild t f by =
  if Float.is_nan f then t.nan <- t.nan + by else if f > 0. then t.infinite <- t.infinite + by else t.negative <- t.negative + by

(* An infinity that stays makes the sum of its kind what it is, and one that can go again is only counted. *)
let change ~stays t (v : Bson.t) by =
  let sign = float_of_int by in
  match v with
  | Int n when Bson.is_int32 n -> add_float t.floats (sign *. float_of_int n); t.ints <- t.ints + by
  | Int n -> add_long t.floats sign (Int64.of_int n); t.longs <- t.longs + by
  | Int64 n ->
    if by < 0 && n = Int64.min_int then (add_long t.floats 1. Int64.max_int; add_long t.floats 1. 1L) else add_long t.floats sign n;
    t.longs <- t.longs + by
  | Float f ->
    if stays || Float.is_finite f then add_float t.floats (sign *. f) else change_wild t f by;
    t.doubles <- t.doubles + by
  | Decimal128 _ ->
    ( match Bson.decimal v with
      | (Infinity _ | Nan) as d when not stays -> change_wild t (Decimal.to_float d) by
      | d -> t.exact <- Decimal.add t.exact (if by < 0 then Decimal.neg d else d));
    t.decimals <- t.decimals + by
  | _ -> ()

let add t v = change ~stays:true t v 1
let enter t v = change ~stays:false t v 1
let leave t v = change ~stays:false t v (-1)

(* If there was one that is none, or infinities went both ways. What its bits are would depend on who has added up which of them. *)
let no_number = Int64.float_of_bits 0x7ff8_0000_0000_0000L
let float { sum; plain; _ } = if not (Float.is_nan sum) then sum else if Float.is_nan plain then no_number else plain

let clear f =
  f.sum <- 0.;
  f.lost <- 0.;
  f.plain <- 0.

(* the sum if it is not finite, for a number that was not, or since the doubles have outgrown their type *)
let wild t =
  if t.nan > 0 || (t.infinite > 0 && t.negative > 0) then Some no_number
  else if t.infinite > 0 then Some Float.infinity
  else if t.negative > 0 then Some Float.neg_infinity
  else match float t.floats with f when Float.is_finite f -> None | f -> Some f

let decimal t =
  match wild t with
  | Some f -> Decimal.(add t.exact (of_float f))
  | None -> Decimal.(add t.exact (add (of_float ~digits:34 (float t.floats)) (of_float ~digits:34 t.floats.lost)))

let double t =
  match wild t with
  | Some f -> f
  (* decimals can leave a rest, although each has been taken away again *)
  | None -> if t.exact == Decimal.zero then float t.floats else Decimal.to_float (decimal t)

let two_63 = 9223372036854775808.

(* both parts are whole. 2^63 itself can come with a rest below zero, and counting goes round *)
let long { sum; lost; _ } =
  if (sum < two_63 || (sum = two_63 && lost < 0.)) && (sum > -.two_63 || (sum = -.two_63 && lost >= 0.)) then
    Some (Int64.add (if sum = two_63 then Int64.min_int else Int64.of_float sum) (Int64.of_float lost))
  else None

(* a kind can leave more often than it came: what a product was as it came can be another kind as it goes *)
let sum t : Bson.t =
  if t.decimals <> 0 then Decimal128 (Decimal.to_string (decimal t))
  else if t.doubles <> 0 then Float (double t)
  else match long t.floats with Some n -> if t.longs = 0 then Num.of_int64 n else Int64 n | None -> Float (float t.floats)

let average t : Bson.t =
  match count t with
  | 0 -> Null
  | n when t.decimals > 0 -> Decimal128 Decimal.(to_string (div (decimal t) (of_int64 (Int64.of_int n))))
  | n -> Float (double t /. float_of_int n)
