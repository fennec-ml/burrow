(* Pairs of numbers of every type, most of them equal or as close to one another as two can be. *)
open Burrow_core

let pick l = List.nth l (Random.int (List.length l))

(* where the form of a key changes, and where a type ends *)
let edges =
  [ 0.; 5e-324; min_float; 0.0078125; 0.5; 1.; 4.; 128.; 1024.; 2147483648.; 9007199254740992.; 9223372036854775808.; 18446744073709551616.; max_float; infinity; nan ]

(* of so many bits as it happens *)
let whole () = Int64.shift_right_logical (Random.bits64 ()) (Random.int 64)

let float () =
  let f =
    match Random.int 6 with
    | 0 -> pick edges
    | 1 -> Int64.to_float (whole ())
    | 2 -> Int64.float_of_bits (Random.bits64 ())
    | 3 -> float_of_int (Random.int 100_000) /. 100.
    | 4 -> Float.ldexp 1. (Random.int 140 - 70)
    | _ -> Random.float 180.
  in
  if Random.bool () then f else -.f

let decimal d = Bson.Decimal128 (Decimal.to_string d)

let typed f : Bson.t =
  let is_below most = Float.is_integer f && Float.abs f < most in
  match Random.int 4 with
  | 0 when is_below 2147483648. -> Int (int_of_float f)
  | 1 when is_below 9223372036854775808. -> Int64 (Int64.of_float f)
  | 2 -> decimal (Decimal.of_float ~digits:34 f)
  | _ -> Float f

(* one more or one less, or a digit behind its last one *)
let beside v : Bson.t =
  match Bson.decimal v with
  | Finite { neg; digits; exp } when Random.bool () -> decimal (Decimal.make ~neg ~digits:(digits ^ pick [ "0"; "1"; "5"; "9" ]) ~exp:(exp - 1) ())
  | d -> ( match Decimal.to_int64 d with Some n -> Int64 (Int64.add n (Int64.of_int (Random.int 3 - 1))) | None -> v)

let pair () =
  let f = float () in
  let a = typed f in
  (a, match Random.int 6 with 0 -> typed (float ()) | 1 -> typed (Float.pred f) | 2 -> typed (Float.succ f) | 3 -> typed f | _ -> beside a)

(* ---- decimals of any length, with any power ------------------------------------------------------------ *)

(* with zeros behind them, or nines, or near to where whole numbers end *)
let digits () =
  let n = pick [ 1; 2; 4; 5; 15; 16; 17; 19; 20; 33; 34; 1 + Random.int 34 ] in
  let some n = String.init n (fun _ -> Char.chr (48 + Random.int 10)) in
  match Random.int 8 with
  | 0 -> let zeros = Random.int n in some (n - zeros) ^ String.make zeros '0'
  | 1 -> String.make n '9'
  | 2 -> "1" ^ String.make (n - 1) '0'
  | 3 -> pick [ "9007199254740992"; "9007199254740993"; "9223372036854775807"; "9223372036854775808"; "18446744073709551616"; "340282366920938463463374607431768"; "5"; "15" ]
  | _ -> some n

(* mostly like that of an amount of money, but it can be where doubles end, or decimals, or anywhere *)
let power () =
  match Random.int 9 with
  | 0 -> 0
  | 1 -> Random.int 80 - 60
  | 2 -> Random.int 800 - 400
  | 3 -> Random.int 12_288 - 6176
  | 4 -> pick [ 6111 - Random.int 4; -6176 + Random.int 4 ]
  | _ -> -Random.int 5

let any_decimal () =
  match Random.int 60 with
  | 0 -> Option.get (Decimal.of_string (pick [ "NaN"; "Infinity"; "-Infinity" ]))
  | 1 -> Decimal.make ~neg:(Random.bool ()) ~digits:"0" ~exp:(power ()) ()
  | _ -> Decimal.make ~neg:(Random.int 4 = 0) ~digits:(digits ()) ~exp:(power ()) ()

(* two that often have something to do with each other *)
let decimals () =
  let a = any_decimal () in
  let b =
    match (a, Random.int 5) with
    | Finite { neg; digits; exp }, 0 -> Decimal.make ~neg:(neg <> (Random.int 4 = 0)) ~digits:(digits ^ pick [ "0"; "00"; "1"; "5"; "9" ]) ~exp:(exp - Random.int 3) ()
    | Finite { exp; _ }, (1 | 2) -> Decimal.make ~neg:(Random.bool ()) ~digits:(digits ()) ~exp:(exp + Random.int 80 - 40) ()
    | _, 3 -> a
    | _ -> any_decimal ()
  in
  (a, b)

let hex s = String.concat " " (List.map (fun c -> Printf.sprintf "%02x" (Char.code c)) (List.of_seq (String.to_seq s)))

(* the first of so many whose keys are in another order than they are themselves *)
let rec wrong pairs =
  if pairs = 0 then None
  else
    let a, b = pair () in
    let x = Query.Key_codec.encode a and y = Query.Key_codec.encode b and sign n = compare n 0 in
    let turned = Query.Key_codec.(String.compare (complement x) (complement y)) in
    let is_beginning = x <> y && (String.starts_with ~prefix:x y || String.starts_with ~prefix:y x) in
    if sign (String.compare x y) = sign (Bson.compare a b) && sign turned = sign (Bson.compare b a) && not is_beginning then wrong (pairs - 1)
    else Some (Printf.sprintf "%s (%s) and %s (%s)" (Bson.to_string a) (hex x) (Bson.to_string b) (hex y))

let%test_unit "the keys of any two numbers are in the order of the numbers [budget 2s: 300,000 pairs]" =
  Random.init 8;
  Option.iter Hunt_unit.fail (wrong 300_000)
