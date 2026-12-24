(* Decimals in C are those of Decimal, of any length and with any power: the same sums to the last digit and zero, and the same order. *)
open Support

external read : string -> string = "burrow_test_read_decimal"
external add : string -> string -> string = "burrow_test_add_decimals"
external multiply : string -> string -> string = "burrow_test_multiply_decimals"
external divide : string -> string -> string = "burrow_test_divide_decimals"
external rest : string -> string -> string = "burrow_test_rest_of_decimals"
external of_double : float -> string = "burrow_test_decimal_of_double"
external nearest_to : float -> string = "burrow_test_decimal_nearest_to"
external to_places : string -> int -> int -> string = "burrow_test_decimal_to_places"
external to_double : string -> float = "burrow_test_double_of_decimal"
external write_numbers_as_in : string -> bool = "burrow_test_write_numbers_as_in"
external compare_them : string -> string -> int = "burrow_test_compare_decimals"
external compare_float : string -> float -> int = "burrow_test_compare_with_double"
external of_text : string -> string = "burrow_test_decimal_of_text"

type below = Between | Itself | Beyond

external below : string -> float * below * int64 * below = "burrow_test_below"

let bytes = Codec.decimal_bytes
let text = Decimal.to_string
let some = Random_numbers.any_decimal
let absolute (d : Decimal.t) = match d with Finite { neg = true; _ } | Infinity { neg = true } -> Decimal.neg d | _ -> d

let%test_unit "any 16 bytes are the decimal that they are to the codec" =
  Random.init 41;
  let given = [| 0; 0; 0 |] in
  for _ = 1 to 100_000 do
    let s = String.init 16 (fun _ -> Char.chr (Random.int 256)) in
    match Codec.decode ("\024\000\000\000\019v\000" ^ s ^ "\000") with
    | Document [ (_, v) ] ->
      let d = Bson.decimal v in
      let kind = match d with Finite { digits = "0"; _ } -> 0 | Finite _ -> 1 | _ -> 2 in
      given.(kind) <- given.(kind) + 1;
      check (Bson.to_string v) (read s = bytes d)
    | _ -> fail "it is another document"
  done;
  check "with too many digits, with as many as there may be, and none at all" (Array.for_all (fun n -> n > 1000) given)

let%test_unit "sums have the same digits" =
  Random.init 42;
  let rounded = ref 0 in
  for _ = 1 to 300_000 do
    let a, b = Random_numbers.decimals () in
    let sum = Decimal.add a b and got = add (bytes a) (bytes b) in
    if Decimal.add ~precision:80 a b <> sum then incr rounded;
    if got <> bytes sum then fail (Printf.sprintf "%s + %s is not %s" (text a) (text b) (text sum))
  done;
  check (Printf.sprintf "%d of them were rounded" !rounded) (!rounded > 30_000)

let%test_unit "products, quotients and rests have the same digits" =
  Random.init 47;
  let rounded = ref 0 and exact = ref 0 and at_the_ends = ref 0 in
  let is what got a b (d : Decimal.t) =
    (match d with Finite { exp; digits; _ } when digits <> "0" && (exp = -6176 || exp = 6111) -> incr at_the_ends | _ -> ());
    if got <> bytes d then fail (Printf.sprintf "%s %s %s is not %s" (text a) what (text b) (text d))
  in
  let compare a b =
    let product = Decimal.mul a b and quotient = Decimal.div a b in
    is "x" (multiply (bytes a) (bytes b)) a b product;
    if Decimal.mul ~precision:80 a b <> product then incr rounded;
    is "/" (divide (bytes a) (bytes b)) a b quotient;
    if Decimal.div ~precision:80 a b = quotient then incr exact;
    is "%" (rest (bytes a) (bytes b)) a b (Decimal.rem a b)
  in
  let of_string s = Option.get (Decimal.of_string s) in
  (* with all its zeros the second one has more than 128 bits, of which the last ones are a small number *)
  compare (Decimal.of_int64 12345678901234L) (of_string "6847079553323086266172404565E+35");
  (* the first power is one behind so many of the 39 digits of the product *)
  for behind = 0 to 45 do compare (of_string "18446744073709551615E-3088") (of_string (Printf.sprintf "18446744073709551615E-%d" (3088 + behind))) done;
  for _ = 1 to 200_000 do
    let a, b = Random_numbers.decimals () in
    compare a b
  done;
  check (Printf.sprintf "%d products were rounded, %d quotients were exact, and %d have the first power or the last" !rounded !exact !at_the_ends)
    (!rounded > 50_000 && !exact > 10_000 && !at_the_ends > 5_000)

let%test_unit "so many digits behind the point" =
  Random.init 50;
  let changed = ref 0 in
  for _ = 1 to 200_000 do
    let d = some () in
    let places =
      match d with
      | Finite { exp; digits; _ } when Random.int 4 > 0 -> Int.max (-6111) (Int.min 6176 (-exp - Random.int (String.length digits + 3)))
      | _ -> Random.int 121 - 20
    in
    List.iteri
      (fun how mode ->
        let expected = Decimal.rescale mode ~places d in
        if expected <> d then incr changed;
        if to_places (bytes d) places how <> bytes expected then fail (Printf.sprintf "%s to %d places is not %s" (text d) places (text expected)))
      [ `Down; `Even; `Ceil; `Floor ]
  done;
  check (Printf.sprintf "%d are others then" !changed) (!changed > 300_000)

let%test_unit "the double that is nearest to one" =
  Random.init 51;
  for _ = 1 to 200_000 do
    let d = some () in
    let expected = Decimal.to_float d and got = to_double (bytes d) in
    if Int64.bits_of_float expected <> Int64.bits_of_float got then fail (Printf.sprintf "%s is %h, and not %h" (text d) expected got)
  done

let same_of_doubles n one =
  for _ = 1 to n do
    let f = one () in
    let first = Decimal.of_float f and all = Decimal.of_float ~digits:34 f in
    if of_double f <> bytes first then fail (Printf.sprintf "%.40g is not %s" f (text first));
    if nearest_to f <> bytes all then fail (Printf.sprintf "%.60g is not next to %s" f (text all))
  done

let%test_unit "a double has 15 digits as a decimal, or as many as there is room for" =
  Random.init 48;
  let near f = f *. (1. +. (Random.float 1e-14 -. 5e-15)) in
  same_of_doubles 300_000 @@ fun () ->
  match Random.int 5 with
  | 0 -> Random_numbers.float ()
  | 1 -> Float.of_string (Printf.sprintf "%d.%02d" (Random.int 1_000_000) (Random.int 100))
  | 2 -> near (10. ** float_of_int (Random.int 100 - 50))
  (* halfway between two of them *)
  | 3 -> Float.of_string (Printf.sprintf "%d5e%d" (100_000_000_000_000 + Random.full_int 900_000_000_000_000) (Random.int 50 - 25))
  | _ -> Float.ldexp (float_of_int (Random.bits ())) (Random.int 200 - 130)

(* A point has two bytes where one writes Persian or Arabic, and C's library writes the largest and the smallest doubles. *)
let%test_unit "whatever the program has for its locale" =
  Random.init 49;
  Fun.protect ~finally:(fun () -> ignore (write_numbers_as_in "C")) @@ fun () ->
  [ "de_DE.UTF-8"; "fa_IR.UTF-8"; "fa_IR"; "ar_SA"; "zh_CN.GB2312" ]
  |> List.iter (fun name -> if write_numbers_as_in name then same_of_doubles 2_000 (fun () -> Float.ldexp (1. +. Random.float 1.) (Random.int 2090 - 1070)))

let%test_unit "they are in the same order, among themselves and among doubles" =
  Random.init 43;
  let same = ref 0 and same_float = ref 0 in
  for _ = 1 to 200_000 do
    let a, b = Random_numbers.decimals () in
    let c = Decimal.compare a b in
    if c = 0 then incr same;
    if Int.compare (compare_them (bytes a) (bytes b)) 0 <> Int.compare c 0 then fail (Printf.sprintf "%s and %s: %d" (text a) (text b) c);
    let f = match Random.int 5 with 0 -> Random_numbers.float () | 1 -> Float.pred (Decimal.to_float a) | 2 -> Float.succ (Decimal.to_float a) | _ -> Decimal.to_float a in
    let a = if Random.int 4 = 0 then Decimal.of_float ~digits:34 f else a in
    let c = Decimal.compare_float a f in
    if c = 0 then incr same_float;
    if Int.compare (compare_float (bytes a) f) 0 <> Int.compare c 0 then fail (Printf.sprintf "%s and %h: %d" (text a) f c)
  done;
  check (Printf.sprintf "%d and %d were equal" !same !same_float) (!same > 10_000 && !same_float > 10_000)

let%test_unit "the double and the whole number below one" =
  Random.init 44;
  let doubles = ref 0 and whole = ref 0 in
  for _ = 1 to 200_000 do
    match absolute (some ()) with
    | Finite _ as d ->
      let f, is_f, n, is_n = below (bytes d) in
      let wrong what = fail (Printf.sprintf "%s: %s %h %Ld" (text d) what f n) in
      (match is_f with
       | Itself -> incr doubles; if Decimal.compare_float d f <> 0 then wrong "is not"
       | Between -> if not (Decimal.compare_float d f > 0 && Decimal.compare_float d (Float.succ f) < 0) then wrong "is not next to"
       | Beyond -> wrong "has a double below it");
      let next n = Decimal.add (Decimal.of_int64 n) (Decimal.of_int64 1L) in
      (match is_n with
       | Itself -> incr whole; if Decimal.compare d (Decimal.of_int64 n) <> 0 then wrong "is not"
       | Between -> if not (Decimal.compare d (Decimal.of_int64 n) > 0 && Decimal.compare d (next n) < 0) then wrong "is not next to"
       | Beyond -> if Decimal.compare d (next Int64.max_int) < 0 then wrong "is not beyond")
    | _ -> ()
  done;
  check (Printf.sprintf "%d were doubles, and %d whole" !doubles !whole) (!doubles > 10_000 && !whole > 10_000)

let%test_unit "a text is what it is to OCaml, or left to that" =
  Random.init 45;
  let known = ref 0 in
  for _ = 1 to 100_000 do
    let d = some () in
    check (text d) (of_text (text d) = bytes d);
    (* and with a letter more or another one *)
    let s = text d and letter () = "0159.-+E eN".[Random.int 11] in
    let at = Random.int (String.length s) in
    let s = if Random.bool () then String.mapi (fun i c -> if i = at then letter () else c) s else String.sub s 0 at ^ String.make 1 (letter ()) ^ String.sub s at (String.length s - at) in
    match of_text s with
    | "" -> ()
    | got -> incr known; if Option.map bytes (Decimal.of_string s) <> Some got then fail (Printf.sprintf "%S is another one" s)
  done;
  check (Printf.sprintf "%d were known" !known) (!known > 10_000)
