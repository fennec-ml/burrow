(* A sum that adds many numbers at once comes to the same bits as Query.Total, which adds one after the other. *)
open Support

external add : float array -> float array -> Query.Total.floats * float * bool = "burrow_test_add_at_once"

let any () = Int64.float_of_bits (Random.bits64 ())
let unit () = Random.float 1.
let sign () = if Random.bool () then 1. else -1.

(* Numbers that are alike, and whether most of them can be added at once. *)
let kinds =
  [|
    ("prices", true, fun () -> float_of_int (Random.int 100_000) /. 100.);
    ("whole numbers", true, fun () -> float_of_int (Random.bits () - 0x2000_0000));
    ("large whole numbers", true, fun () -> Int64.to_float (Int64.shift_right (Random.bits64 ()) 12));
    ("from 0 to 1", true, unit);
    ("on both sides of 0", true, fun () -> (unit () -. 0.5) *. 1000.);
    ("always the same", true, fun () -> 0.1);
    ("mostly 0", true, fun () -> if Random.int 4 = 0 then float_of_int (Random.int 1000) else if Random.bool () then 0. else -0.);
    ("of any size", false, fun () -> sign () *. Float.ldexp (unit ()) (Random.int 60 - 30));
    ("powers of two", false, fun () -> Float.ldexp 1. (Random.int 100 - 50));
    ("nearly in the middle between two", false, fun () -> sign () *. (1. +. (float_of_int (Random.int 4) *. epsilon_float)) *. Float.ldexp 1. (26 * Random.int 3));
    ("some infinite, or none", false, fun () -> match Random.int 200 with 0 -> infinity | 1 -> nan | 2 -> neg_infinity | _ -> 1.5);
    ("close to the least", false, fun () -> Float.ldexp (unit ()) (Random.int 60 - 1060));
    ("close to the greatest", false, fun () -> sign () *. Float.ldexp (unit ()) (1024 - Random.int 12));
    ("anything", false, any);
  |]

let bits x = Int64.bits_of_float (Query.Total.float x)

let same (a : Query.Total.floats) (b : Query.Total.floats) =
  bits a = bits b && (Float.is_nan (Query.Total.float a) || Float.equal (a.lost +. 0.) (b.lost +. 0.))

let%test_unit "many numbers at once come to what they do one after the other" =
  Random.init 32;
  let show (t : Query.Total.floats) = Printf.sprintf "%h and %h, or %h" t.sum t.lost t.plain in
  let of_kind (name, most, number) =
    let at_once = ref 0 and rounds = 3000 in
    for _ = 1 to rounds do
      (* now and then one of another kind is among them, and what was there before is of any *)
      let _, _, other = kinds.(Random.int (Array.length kinds)) in
      let mixed = Random.int 4 = 0 in
      let one _ = if mixed && Random.int 100 = 0 then other () else number () in
      let before = Array.init (Random.int 40) (fun _ -> if mixed then other () else number ()) in
      let numbers = Array.init (if Random.int 4 = 0 then Random.int 12 else Random.int 513) one in
      let expected = Query.Total.floats () in
      Array.iter (Query.Total.add_float expected) before;
      Array.iter (Query.Total.add_float expected) numbers;
      let got, number, could = add before numbers in
      if could then incr at_once;
      if not (same expected got && Int64.bits_of_float number = bits got) then
        fail (Printf.sprintf "%s, %d behind %d: %s, and not %s" name (Array.length numbers) (Array.length before) (show got) (show expected))
    done;
    if most && !at_once < rounds / 2 then fail (Printf.sprintf "%s: only %d of %d at once" name !at_once rounds);
    if !at_once = 0 || !at_once = rounds then fail (Printf.sprintf "%s: %d of %d at once" name !at_once rounds)
  in
  Array.iter of_kind kinds

let others = List.map Int64.float_of_bits [ 0x7ff8_0000_0000_0001L; 0xfff8_0000_0000_0000L ]
let to_nothing = [ [ infinity; neg_infinity ]; [ neg_infinity; infinity; 1. ]; others; List.rev others; [ infinity; neg_infinity; nan ]; [ nan; infinity; neg_infinity ] ]

(* and not one of those that they were, or that a processor makes of infinities *)
let%test_unit "what is no number has always the same bits" =
  let is what f = if Int64.bits_of_float f <> 0x7ff8_0000_0000_0000L then fail (Printf.sprintf "%s has %Lx" what (Int64.bits_of_float f)) in
  let summed numbers = let t = Query.Total.floats () in List.iter (Query.Total.add_float t) numbers; Query.Total.float t in
  let deviation numbers =
    let fold = Query.Fold.deviation ~sample:false () in
    List.iter (fun f -> fold.add (Bson.Float f)) numbers;
    match fold.result () with Float f -> f | v -> fail (Bson.to_string v)
  in
  List.iter (fun numbers -> is "a sum" (summed numbers); is "a deviation" (deviation numbers)) to_nothing

external decimal_sum : float array -> bool -> string -> string = "burrow_test_decimal_sum"

let%test_unit "with decimals among them they come to the same digits" =
  Random.init 33;
  let bytes (d : Decimal.t) = Codec.decimal_bytes d in
  for _ = 1 to 100_000 do
    let name, _, number = kinds.(Random.int (Array.length kinds)) in
    let numbers = Array.init (1 + Random.int 6) (fun _ -> number ()) and exact = Random_numbers.any_decimal () in
    let are_whole = Array.for_all (fun x -> Float.is_integer x && Float.abs x < 9e18) numbers in
    let is are_doubles =
      let there = Query.Total.make () in
      Array.iter (fun x -> Query.Total.add there (if are_doubles then Float x else Int64 (Int64.of_float x))) numbers;
      Query.Total.add there (Decimal128 (Decimal.to_string exact));
      let expected = Query.Total.sum there in
      if decimal_sum numbers are_doubles (bytes exact) <> bytes (Bson.decimal expected) then
        fail (Printf.sprintf "%s, %d of them and %s: not %s" name (Array.length numbers) (Decimal.to_string exact) (Bson.to_string expected))
    in
    is true;
    if are_whole then is false
  done
