open Refused

(* ISO 3 and IEC 60063, as MongoDB has them: R40 is without 335, and R80 without the numbers of R40 *)
let r40 =
  [ 100; 106; 112; 118; 125; 132; 140; 150; 160; 170; 180; 190; 200; 212; 224; 236; 250; 265; 280; 300; 315; 335; 355; 375; 400; 425; 450; 475; 500; 530;
    560; 600; 630; 670; 710; 750; 800; 850; 900; 950 ]

let r80 =
  [ 103; 109; 115; 122; 128; 136; 145; 155; 165; 175; 185; 195; 206; 218; 230; 243; 258; 272; 290; 307; 325; 345; 365; 387; 412; 437; 462; 487; 515; 545;
    575; 615; 650; 690; 730; 775; 825; 875; 925; 975 ]

let e24 = [ 10; 11; 12; 13; 15; 16; 18; 20; 22; 24; 27; 30; 33; 36; 39; 43; 47; 51; 56; 62; 68; 75; 82; 91 ]
let e192 () = List.init 192 (fun i -> if i = 185 then 920 else int_of_float (Float.round (100. *. (10. ** (float_of_int i /. 192.)))))
let every n = List.filteri (fun i _ -> i mod n = 0)

let series = function
  | "R5" -> [ 10; 16; 25; 40; 63 ]
  | "R10" -> every 4 r40
  | "R20" -> every 2 r40
  | "R40" -> List.filter (fun n -> n <> 335) r40
  | "R80" -> r80
  | "1-2-5" -> [ 10; 20; 50 ]
  | "E6" -> every 4 e24
  | "E12" -> every 2 e24
  | "E24" -> e24
  | "E48" -> every 4 (e192 ())
  | "E96" -> every 2 (e192 ())
  | "E192" -> e192 ()
  | name -> refuse 40257 "Unknown rounding granularity '%s'" name

let ten = Bson.decimal (Int 10)
let times n (scale : Bson.t) = Option.get (Num.mul (Float (float_of_int n)) scale)

(* The first number beyond [v] of a series that goes on, ten times as large or a tenth, at both of its ends. *)
let beyond series direction v =
  let up = direction = `Up in
  let series = if up then series else List.rev series in
  let passes n scale = let c = Bson.compare (times n scale) v in if up then c > 0 else c < 0 in
  let larger (scale : Bson.t) : Bson.t = match scale with Float f -> Float (f *. 10.) | d -> Decimal128 Decimal.(to_string (mul (Bson.decimal d) ten)) in
  let smaller (scale : Bson.t) : Bson.t = match scale with Float f -> Float (f /. 10.) | d -> Decimal128 Decimal.(to_string (div (Bson.decimal d) ten)) in
  let before, behind = if up then (smaller, larger) else (larger, smaller) in
  let first = List.hd series and last = List.nth series (List.length series - 1) in
  let rec go scale =
    match List.find_opt (fun n -> passes n scale) series with
    | None -> go (behind scale)
    | Some n when n = first && passes last (before scale) -> go (before scale)
    | Some n -> times n scale
  in
  go (match (v : Bson.t) with Decimal128 _ -> Decimal128 "1" | _ -> Float 1.)

(* A power of two is an int as long as it fits *)
let power_of_two direction v : Bson.t =
  let share, exponent = Float.frexp (Option.get (Bson.as_float v)) in
  let n = if direction = `Up then exponent else if share = 0.5 then exponent - 2 else exponent - 1 in
  let power = Float.ldexp 1. n in
  match v with
  | Decimal128 _ -> Decimal128 (Decimal.to_string (Decimal.of_float ~digits:34 power))
  | _ -> if n >= 0 && n <= 62 then Num.of_int64 (Int64.of_float power) else Float power

let check v =
  match Bson.as_float v with
  | None -> refuse 40258 "$bucketAuto can specify a 'granularity' with numeric boundaries only, but found a value with type: %s" (Schema.type_name v)
  | Some f when Float.is_nan f -> refuse 40259 "$bucketAuto can specify a 'granularity' with numeric boundaries only, but found a NaN"
  | Some f -> if f < 0. then refuse 40260 "$bucketAuto can specify a 'granularity' with non-negative numbers only, but found a negative number: %s" (Bson.to_string v)

let find name =
  let round = if name = "POWERSOF2" then power_of_two else beyond (series name) in
  fun direction v ->
    match Bson.as_float v with
    | Some f when f = Float.infinity -> refuse 11785400 "A granularity rounder can only round finite numbers"
    | Some f when f <> 0. -> round direction v
    | _ -> v
