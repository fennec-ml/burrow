(* The first byte says the type, in the order of {!Bson.type_rank}: it is from the first of a pair on and before the second. Two is the inside of an
   empty array, and a cell of a place begins with one between null and the numbers. None is 0 or 255, whichever way round it is. *)
let first_bytes =
  [| (0x01, 0x02); (0x03, 0x04); (0x40, 0xc0); (0xc0, 0xc1); (0xc1, 0xc2); (0xc2, 0xc3); (0xc3, 0xc4); (0xc4, 0xc5); (0xc5, 0xc7); (0xc7, 0xca);
     (0xca, 0xcb); (0xcb, 0xcc); (0xcc, 0xcd); (0xcd, 0xce); (0xce, 0xcf) |]

let bracket rank = let byte n = String.make 1 (Char.chr n) and first, behind = first_bytes.(rank) in (byte first, byte behind)
let first_byte v = fst first_bytes.(Bson.type_rank v)

(* that of a number, a bool or a date is a part of the value *)
let begins_with_type : Bson.t -> bool = function Int _ | Int64 _ | Float _ | Decimal128 _ | Bool _ | Date _ -> false | _ -> true
let complement s = String.map (fun c -> Char.unsafe_chr (255 - Char.code c)) s

(* ---- texts ------------------------------------------------------------------------------------------------ *)

(* zero is the end, so a zero in the text becomes 1 1, and a one 1 2 *)
let rec has_low s last = last >= 0 && (String.unsafe_get s last <= '\001' || has_low s (last - 1))
let has_low s = has_low s (String.length s - 1)

let add_letters b s =
  if has_low s then
    String.iter (fun c -> if c <= '\001' then begin Buffer.add_char b '\001'; Buffer.add_uint8 b (Char.code c + 1) end else Buffer.add_char b c) s
  else Buffer.add_string b s

let add_text b s = add_letters b s; Buffer.add_char b '\000'

(* ---- numbers ----------------------------------------------------------------------------------------------

   A positive number begins with the power of two that is in it, one byte for each from 2^-7 to 2^52. What it has beside that comes in sevens of bits,
   and in the last bit of each byte is a one if there is more, so that 0 has one byte, 200 two, 30,000 three and 19.99 nine. All others have nine: those
   from 2^53 to 2^63 as whole numbers, smaller and greater ones as the bits of the double, which sort as they do.

   The last bit of the ninth byte is a one if the number is none of these, but between it and the next. Then its digits follow.

   A negative number is the positive one with all bytes turned around, and NaN the one behind the negative infinity. *)

let zero = 0x80
let small = 0x81
let one = 0x89
let whole = 0xbe
let great = 0xbf
let two_53 = 9007199254740992.
let two_63 = 9223372036854775808.

let add_nine b first n ~exactly =
  Buffer.add_uint8 b first;
  Buffer.add_int64_be b (Int64.logor (Int64.shift_left n 1) (if exactly then 0L else 1L))

(* The 52 bits are taken as two times 28, the last four of them zeros, for in JavaScript an integer has 32 bits and one of 64 is slow. *)
let add_double b ~exactly f =
  let bits = Int64.bits_of_float f in
  let high = Int64.to_int (Int64.shift_right_logical bits 32) and low = Int64.to_int bits in
  let power = (high lsr 20) - 1023 in
  if f = 0. && exactly then Buffer.add_uint8 b zero
  else if power >= -7 && power < 53 then begin
    Buffer.add_uint8 b (one + power);
    let first = ((high land 0xfffff) lsl 8) lor ((low lsr 24) land 255) and second = (low land 0xffffff) lsl 4 in
    let rec sevens i =
      let half = if i < 4 then first else second and behind = 7 * (3 - (i land 3)) in
      let more = (not exactly) || half land ((1 lsl behind) - 1) > 0 || (i < 4 && second > 0) in
      Buffer.add_uint8 b ((2 * ((half lsr behind) land 127)) + Bool.to_int more);
      if more && i < 7 then sevens (i + 1)
    in
    sevens 0
  end
  else if power < 0 then add_nine b small bits ~exactly
  else if power < 63 then add_nine b whole (Int64.of_float f) ~exactly
  else add_nine b great (if Float.is_nan f then 0x7ff8_0000_0000_0000L else bits) ~exactly

(* what sets it apart from others that are between the same two *)
let add_digits b digits ~exp =
  let n = ref (String.length digits) in
  while !n > 1 && digits.[!n - 1] = '0' do decr n done;
  Buffer.add_uint16_be b (exp + String.length digits + 0x4000);
  Buffer.add_string b (String.sub digits 0 !n);
  Buffer.add_char b '\000'

let add_decimal b (d : Decimal.t) =
  match d with
  | Nan -> add_double b ~exactly:true Float.nan
  | Infinity _ -> add_double b ~exactly:true Float.infinity
  | Finite { digits; exp; _ } -> (
    let f = Decimal.to_float d in
    match Decimal.compare_float d f with
    | 0 -> add_double b ~exactly:true f
    | c ->
      let below = if c < 0 then Float.pred f else f in
      let itself = if below < two_53 then None else Decimal.to_int64 d in
      let exactly = match itself with Some n -> Decimal.compare d (Decimal.of_int64 n) = 0 | None -> false in
      (match itself with Some n -> add_nine b whole n ~exactly | None -> add_double b ~exactly below);
      if not exactly then add_digits b digits ~exp)

(* there is no zero below zero *)
let is_below_zero : Decimal.t -> bool = function Finite { neg; digits; _ } -> neg && digits <> "0" | Infinity { neg } -> neg | Nan -> true

let turned add b v =
  let own = Buffer.create 16 in
  add own v;
  Buffer.add_string b (complement (Buffer.contents own))

let add_float b f = if f >= 0. then add_double b ~exactly:true f else turned (add_double ~exactly:true) b (Float.abs f)

let add_int64 b n =
  let add b n = if Int64.compare n 0x20_0000_0000_0000L < 0 then add_double b ~exactly:true (Int64.to_float n) else add_nine b whole n ~exactly:true in
  if Int64.compare n 0L >= 0 then add b n else if n = Int64.min_int then add_float b (-.two_63) else turned add b (Int64.neg n)

let add_number b (v : Bson.t) =
  match v with
  | Float f -> add_float b f
  | Int n when abs n < 0x4000_0000 -> add_float b (float_of_int n)
  | Int n -> add_int64 b (Int64.of_int n)
  | Int64 n -> add_int64 b n
  | _ -> let d = Bson.decimal v in if is_below_zero d then turned add_decimal b (Decimal.neg d) else add_decimal b d

(* ---- all others ------------------------------------------------------------------------------------------- *)

(* Nearly all are not 4,000 years away from 1970, and these have two bytes less. *)
let add_date b n =
  let far = 0x8000_0000_0000L in
  let after = Int64.add n far in
  if Int64.compare n (Int64.neg far) >= 0 && Int64.compare n far < 0 then begin
    Buffer.add_uint8 b 0xc8;
    Buffer.add_uint16_be b (Int64.to_int (Int64.shift_right_logical after 32));
    Buffer.add_int32_be b (Int64.to_int32 after)
  end
  else begin
    Buffer.add_uint8 b (if Int64.compare n 0L < 0 then 0xc7 else 0xc9);
    Buffer.add_int64_be b n
  end

let add_int b n = Buffer.add_int32_be b (Int32.of_int n)

let rec add b v =
  if begins_with_type v then Buffer.add_uint8 b (first_byte v);
  add_value b v

and add_value b (v : Bson.t) =
  match v with
  | Min_key | Null | Max_key -> ()
  | Int _ | Int64 _ | Float _ | Decimal128 _ -> add_number b v
  | String s | Symbol s | Code s -> add_text b s
  | Document d -> add_fields b d
  | Array l -> Pace.step (); List.iter (add b) l; Buffer.add_char b '\000'
  | Binary { subtype; data } ->
    let data = Bson.payload ~subtype data in
    let n = String.length data in
    if n < 255 then Buffer.add_uint8 b n else begin Buffer.add_uint8 b 255; add_int b n end;
    Buffer.add_uint8 b (subtype land 255);
    Buffer.add_string b data
  | Object_id h -> Buffer.add_string b (Codec.object_id_bytes h)
  | Bool x -> Buffer.add_uint8 b (if x then 0xc6 else 0xc5)
  | Date n -> add_date b n
  | Timestamp { t; i } -> add_int b t; add_int b i
  | Regex { pattern; options } -> add_text b pattern; add_text b options
  | Code_with_scope (code, scope) -> add_text b code; add_fields b scope

(* the type of a field counts before its name, and that before its value *)
and add_fields b d =
  Pace.step ();
  List.iter (fun (name, v) -> Buffer.add_uint8 b (first_byte v); Buffer.add_string b name; Buffer.add_char b '\000'; add_value b v) d;
  Buffer.add_char b '\000'

let of_id = String.make 1 (Char.chr (first_byte (Object_id ""))) and of_text = Char.chr (first_byte (String ""))

let encode (v : Bson.t) =
  match v with
  (* what nearly all ids are *)
  | Object_id id -> Codec.object_id_bytes ~before:of_id id
  | String s when not (has_low s) ->
    let n = String.length s in
    let out = Bytes.make (n + 2) '\000' in
    Bytes.unsafe_set out 0 of_text;
    Bytes.blit_string s 0 out 1 n;
    Bytes.unsafe_to_string out
  | _ when v == Path.empty -> "\002"
  | _ ->
    let b = Buffer.create 32 in
    add b v;
    Buffer.contents b

let%fixture oid () = String.make 24

(* values that are close to one another, of every type *)
let%fixture rec value depth : Bson.t =
  let pick l = List.nth l (Random.int (List.length l)) in
  let text () = String.init (Random.int 4) (fun _ -> pick [ 'a'; 'b'; '\000'; '\001'; '\255' ]) in
  let number () : Bson.t =
    let big = pick [ 9007199254740992L; Int64.max_int; Int64.min_int; -9007199254740993L; 0L; 5L ] in
    match Random.int 5 with
    | 0 -> Int (Random.int 7 - 3)
    | 1 -> Int64 (Int64.add big (Int64.of_int (Random.int 5 - 2)))
    | 2 -> Float (pick [ Stdlib.nan; infinity; neg_infinity; 0.; -0.; 0.1; -0.1; 5e-324; -5e-324; 1e300; 9007199254740992.; 9007199254740994.; 9.2233720368547758e18; 2.; 2.5 ])
    | 3 -> Decimal128 (pick [ "0.1"; "-0.1"; "0.10000000000000000555"; "9007199254740993"; "9007199254740993.5"; "1E+400"; "-1E+400"; "1E-400"; "-1E-400"; "2.50"; "NaN"; "Infinity"; "9223372036854775807"; "0E+3" ])
    | _ -> Float (float_of_int (Random.int 9 - 4) /. 2.)
  in
  match Random.int (if depth = 0 then 14 else 18) with
  | 0 -> Null
  | 1 -> pick [ Bson.Min_key; Max_key ]
  | 2 | 3 | 4 | 5 -> number ()
  | 6 | 7 -> String (text ())
  | 8 -> Object_id ((oid ()) (pick [ '0'; 'a'; 'f' ]))
  | 9 -> Bool (Random.bool ())
  | 10 -> Date (Int64.add (pick [ 0L; 0L; 0x8000_0000_0000L; -0x8000_0000_0000L; Int64.max_int ]) (Int64.of_int (Random.int 5 - 2)))
  | 11 -> Timestamp { t = pick [ 0; 1; 0xffffffff ]; i = Random.int 3 }
  | 12 -> Binary { subtype = Random.int 3; data = (match Random.int 4 with 0 -> String.make (250 + Random.int 8) 'b' | _ -> text ()) }
  | 13 -> pick [ Bson.Regex { pattern = "a"; options = pick [ ""; "i" ] }; Code (text ()); Symbol "a"; Code_with_scope ("a", [ ("b", number ()) ]) ]
  | 14 | 15 -> Array (List.init (Random.int 3) (fun _ -> value (depth - 1)))
  | _ -> Document (List.init (Random.int 3) (fun _ -> (pick [ "a"; "b"; "ab"; "" ], value (depth - 1))))

let%fixture sign n = compare n 0

let%test_unit "any two values, and what follows them [budget 300ms: 200,000 pairs by chance]" =
  Random.init 7;
  let hex x = String.concat "" (List.map (fun c -> Printf.sprintf "%02x" (Char.code c)) (List.of_seq (String.to_seq x))) in
  for _ = 1 to 200_000 do
    let a = value 2 and b = value 2 in
    let x = encode a and y = encode b in
    if sign (String.compare x y) <> sign (Bson.compare a b) then
      Hunt_unit.fail (Printf.sprintf "%s and %s are %d but %s and %s" (Bson.to_string a) (Bson.to_string b) (Bson.compare a b) (hex x) (hex y));
    let rough = Int.compare (Bson.prefix a) (Bson.prefix b) in
    if rough <> 0 && sign rough <> sign (Bson.compare a b) then Hunt_unit.fail (Printf.sprintf "the prefixes of %s and %s" (Bson.to_string a) (Bson.to_string b));
    if x <> y && (String.starts_with ~prefix:x y || String.starts_with ~prefix:y x) then
      Hunt_unit.fail (Printf.sprintf "%s begins %s" (Bson.to_string a) (Bson.to_string b));
    if sign (String.compare (complement x) (complement y)) <> sign (Bson.compare b a) then Hunt_unit.fail "turned around"
  done

let%test_unit "how long they are" =
  let size expected (v : Bson.t) = Hunt_unit.check_eq (Bson.to_string v) ~show:string_of_int ~expected ~got:(String.length (encode v)) in
  List.iter (fun (expected, l) -> List.iter (size expected) l)
    [ (1, [ Bson.Int 0; Float (-0.); Decimal128 "-0"; Null; Bool true ]);
      (2, [ Int 5; Int64 200L; Int (-200); Float 4.5; Decimal128 "100"; Int 1000; String "" ]);
      (3, [ Int 501; Int (-30_000); Float 1e6; Float 0.501953125; String "a" ]);
      (7, [ Date 1_700_000_000_000L; Date (-1L) ]);
      (9, [ Float 19.99; Float (-0.1); Int64 1_234_567_890_123_456_789L; Int64 Int64.min_int; Float 1e-300; Float infinity; Date Int64.max_int ]);
      (13, [ Object_id ((oid ()) '0') ]);
      (19, [ Binary { subtype = 4; data = String.make 16 'u' } ]) ]

let%test "an empty array's inside is between MinKey and null" =
  let e = encode Path.empty in
  encode Min_key < e && e < encode Null

let nan = encode (Float Float.nan)

let beginning s =
  let b = Buffer.create 32 in
  Buffer.add_uint8 b (first_byte (String s));
  add_letters b s;
  Buffer.contents b

let rec successor s =
  match String.length s - 1 with
  | -1 -> None
  | last when s.[last] = '\255' -> successor (String.sub s 0 last)
  | last ->
    let next = Bytes.of_string s in
    Bytes.set_uint8 next last (Char.code s.[last] + 1);
    Some (Bytes.unsafe_to_string next)
