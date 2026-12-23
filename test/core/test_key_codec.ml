(* Encoded values sort as the values do. *)
open Burrow_core
open Query
open Hunt_unit

let oid = String.make 24

(* values that are close to one another, of every type *)
let rec value depth : Bson.t =
  let pick l = List.nth l (Random.int (List.length l)) in
  let text () = String.init (Random.int 4) (fun _ -> pick [ 'a'; 'b'; '\000'; '\001'; '\255' ]) in
  let number () : Bson.t =
    let big = pick [ 9007199254740992L; Int64.max_int; Int64.min_int; -9007199254740993L; 0L; 5L ] in
    match Random.int 5 with
    | 0 -> Int (Random.int 7 - 3)
    | 1 -> Int64 (Int64.add big (Int64.of_int (Random.int 5 - 2)))
    | 2 -> Float (pick [ nan; infinity; neg_infinity; 0.; -0.; 0.1; -0.1; 5e-324; -5e-324; 1e300; 9007199254740992.; 9007199254740994.; 9.2233720368547758e18; 2.; 2.5 ])
    | 3 -> Decimal128 (pick [ "0.1"; "-0.1"; "0.10000000000000000555"; "9007199254740993"; "9007199254740993.5"; "1E+400"; "-1E+400"; "1E-400"; "-1E-400"; "2.50"; "NaN"; "Infinity"; "9223372036854775807"; "0E+3" ])
    | _ -> Float (float_of_int (Random.int 9 - 4) /. 2.)
  in
  match Random.int (if depth = 0 then 14 else 18) with
  | 0 -> Null
  | 1 -> pick [ Bson.Min_key; Max_key ]
  | 2 | 3 | 4 | 5 -> number ()
  | 6 | 7 -> String (text ())
  | 8 -> Object_id (oid (pick [ '0'; 'a'; 'f' ]))
  | 9 -> Bool (Random.bool ())
  | 10 -> Date (Int64.of_int (Random.int 5 - 2))
  | 11 -> Timestamp { t = pick [ 0; 1; 0xffffffff ]; i = Random.int 3 }
  | 12 -> Binary { subtype = Random.int 3; data = text () }
  | 13 -> pick [ Bson.Regex { pattern = "a"; options = pick [ ""; "i" ] }; Code (text ()); Symbol "a"; Code_with_scope ("a", [ ("b", number ()) ]) ]
  | 14 | 15 -> Array (List.init (Random.int 3) (fun _ -> value (depth - 1)))
  | _ -> Document (List.init (Random.int 3) (fun _ -> (pick [ "a"; "b"; "ab"; "" ], value (depth - 1))))

let sign n = compare n 0

let%test_unit "any two values, and what follows them" =
  Random.init 7;
  let hex x = String.concat "" (List.map (fun c -> Printf.sprintf "%02x" (Char.code c)) (List.of_seq (String.to_seq x))) in
  for _ = 1 to 200_000 do
    let a = value 2 and b = value 2 in
    let x = Key_codec.encode a and y = Key_codec.encode b in
    if sign (String.compare x y) <> sign (Bson.compare a b) then
      fail (Printf.sprintf "%s and %s are %d but %s and %s" (Bson.to_string a) (Bson.to_string b) (Bson.compare a b) (hex x) (hex y));
    let rough = Int.compare (Bson.prefix a) (Bson.prefix b) in
    if rough <> 0 && sign rough <> sign (Bson.compare a b) then fail (Printf.sprintf "the prefixes of %s and %s" (Bson.to_string a) (Bson.to_string b));
    if x <> y && (String.starts_with ~prefix:x y || String.starts_with ~prefix:y x) then
      fail (Printf.sprintf "%s begins %s" (Bson.to_string a) (Bson.to_string b));
    if sign (String.compare (Key_codec.complement x) (Key_codec.complement y)) <> sign (Bson.compare b a) then fail "turned around"
  done

let%test "an empty array's inside is between MinKey and null" =
  let e = Key_codec.encode Path.empty in
  Key_codec.encode Min_key < e && e < Key_codec.encode Null

let () = exit (run ())
