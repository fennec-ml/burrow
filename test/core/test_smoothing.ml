(* The mean that is kept in two doubles is that of the decimals, to the last bit. *)
open Hunt_unit
open Burrow_core
open Query

(* as MongoDB does it *)
let in_decimals alpha numbers =
  let rest = Decimal.(add (of_int64 1L) (neg alpha)) in
  let next (mean, decimals) v =
    let x = Num.to_decimal v and decimals = decimals || match v with Bson.Decimal128 _ -> true | _ -> false in
    let mean = match mean with None -> x | Some mean -> Decimal.(add (mul x alpha) (mul mean rest)) in
    let shown : Bson.t = if decimals then Num.of_decimal mean else Float (Decimal.to_float mean) in
    ((Some mean, decimals), shown)
  in
  snd (List.fold_left_map next (None, false) numbers)

let pick l = List.nth l (Random.int (List.length l))
let decimal s = Option.get (Decimal.of_string s)
let bits : Bson.t -> string = function Float f -> Printf.sprintf "%h %Lx" f (Int64.bits_of_float f) | v -> Bson.to_string v

let same alpha numbers =
  let mean = Smoothing.make ~alpha in
  let got = List.map (Smoothing.add mean) numbers in
  let what () = Printf.sprintf "%s of %s" (Decimal.to_string alpha) (String.concat " " (List.map bits numbers)) in
  List.iter2 (fun expected got -> if bits expected <> bits got then fail (Printf.sprintf "%s: %s, and not %s" (what ()) (bits got) (bits expected))) (in_decimals alpha numbers) got

let%test_unit "whatever the numbers are" =
  Random.init 3;
  let edges = [ 0.; -0.; 1e15; 999999999999999.5; 99999999999999.95; 1e14; 5e-324; 1e300; 1e-8; 1e-9; 0.1; 1. /. 3.; infinity; nan; 4503599627370497.; 562949953421312.25; 0.5; 2.5 ] in
  let kinds : (unit -> Bson.t) list =
    [ (fun () -> Float (float_of_int (Random.int 100_000 - 50_000) /. 100.));
      (fun () -> Float (Random.float 100. -. 50.));
      (fun () -> Float (Float.ldexp (Random.float 2. -. 1.) (Random.int 60 - 30)));
      (fun () -> Int (Random.int 2000 - 1000));
      (fun () -> Float 20.5);
      (fun () -> Float (float_of_int (Random.int 64) /. 16.)) ]
  in
  let rare : (unit -> Bson.t) list = [ (fun () -> Float (pick edges)); (fun () -> Int64 (Random.int64 Int64.max_int)); (fun () -> Decimal128 "1.1"); (fun () -> Int 0x7fffffffffff) ] in
  for _ = 1 to 600 do
    let alpha = match Random.int 3 with 0 -> decimal (pick [ "0.5"; "0.25"; "0.1"; "0.999999"; "1E-120"; "0.3333333333333333333333333333333333" ]) | 1 -> Decimal.of_float (Random.float 1. +. 1e-9) | _ -> Decimal.(div (of_int64 2L) (of_int64 (Int64.of_int (2 + Random.int 50)))) in
    let kind = pick kinds and seldom = pick [ 0; 0; 0; 20; 3 ] in
    same alpha (List.init (1 + Random.int 60) (fun _ -> if seldom > 0 && Random.int seldom = 0 then pick rare () else if Random.int 9 = 0 then pick kinds () else kind ()))
  done

(* Half of the last bit of a double cannot be told from less than that, and then the decimals say it. *)
let%test_unit "in the middle of two doubles" =
  let near = 4503599627370497. in
  same (decimal "0.5") [ Float 1.; Float 1.0000000000000002; Float 1. ];
  List.iter (fun n -> same (decimal "0.5") [ Int n; Int (n + 1); Int n; Int 3 ]) [ 1; 0x7ffffffe; 8191 ];
  same (decimal "0.5") [ Float (near /. 8.); Float ((near /. 8.) +. 0.125); Float 1. ];
  same (decimal "0.25") (List.init 200 (fun k -> Bson.Float (Float.ldexp 1. (k mod 50))))

let%test_unit "it goes to nothing" = List.iter (fun x -> same (decimal "0.7") (Bson.Float x :: List.init 700 (fun _ -> Bson.Float 0.))) [ 1.1; 1e-7; -123456789012345. ]
