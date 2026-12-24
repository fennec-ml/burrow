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
