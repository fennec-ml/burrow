(* The binary form: the exact bytes, nothing lost, and no harm from bytes that somebody made up. *)
open Burrow_core
open Hunt_unit

let hex s =
  let digits = String.concat "" (String.split_on_char ' ' s) in
  String.init (String.length digits / 2) (fun i -> Char.chr (int_of_string ("0x" ^ String.sub digits (2 * i) 2)))

let to_hex s = String.concat "" (List.map (fun c -> Printf.sprintf "%02x" (Char.code c)) (List.of_seq (String.to_seq s)))
let oid = "0123456789abcdef01234567"

let every : (string * Bson.t) list =
  [ ("float", Float 3.14); ("nan", Float nan); ("string", String "h\xc3\xa9llo\000w"); ("doc", Bson.doc [ ("a", Bson.doc []) ]); ("array", Array [ Int 1; String "two"; Array [] ]);
    ("binary", Binary { subtype = 0; data = "\000\001\255tail" }); ("old binary", Binary { subtype = 2; data = "xy" });
    ("uuid", Binary { subtype = 4; data = String.make 16 'u' }); ("oid", Object_id oid); ("bool", Bool true);
    ("date", Date (-1L)); ("null", Null); ("regex", Regex { pattern = "^a.*z$"; options = "i" }); ("code", Code "f()");
    ("scoped", Code_with_scope ("x", [ ("x", Bson.int 9) ])); ("symbol", Symbol "s"); ("int", Int (-42)); ("int64", Int64 Int64.min_int);
    ("timestamp", Timestamp { t = 0xffffffff; i = 7 }); ("decimal", Decimal128 "1.10"); ("min", Min_key); ("max", Max_key) ]

let round doc = Codec.decode (Codec.encode doc)

let%test_unit "every type comes back as it was" =
  let d = Bson.doc every in
  check_eq "all together" ~show:Bson.to_string ~equal:Bson.same ~expected:d ~got:(round d);
  List.iter (fun (name, v) -> check_eq name ~show:Bson.to_string ~equal:Bson.same ~expected:(Bson.doc [ (name, v) ]) ~got:(Codec.decode_fields [ name ] (Codec.encode d))) every

let%test_unit "the length without the bytes" =
  let is what doc = check_eq what ~show:string_of_int ~expected:(String.length (Codec.encode doc)) ~got:(Codec.length doc) in
  is "every type" (Bson.doc every);
  is "each in an array of 101" (Bson.doc (List.map (fun (name, v) -> (name, Bson.Array (List.init 101 (fun _ -> v)))) every));
  let levels n = List.fold_left (fun d _ -> Bson.doc [ ("a", d) ]) (Bson.int 1) (List.init n Fun.id) in
  let deeper d = match Codec.length ~deepest:3 d with _ -> false | exception Refused.Refused (15, _) -> true in
  check "3 levels, and an empty one" ((not (deeper (levels 3))) && not (deeper (Bson.doc [ ("a", Bson.doc [ ("a", Bson.doc [ ("a", Bson.doc []) ]) ]) ])));
  check "4 levels" (deeper (levels 4))

let%test_unit "the bytes are those of the specification" =
  let is what bytes doc = check_eq what ~show:to_hex ~expected:(hex bytes) ~got:(Codec.encode (Bson.doc doc)) in
  is "empty" "05000000 00" [];
  is "int32" "0c000000 10 6100 01000000 00" [ ("a", Int 1) ];
  is "int64" "10000000 12 6100 00f2052a01000000 00" [ ("a", Int 5_000_000_000) ];
  is "the array of the specification" "26000000 04 42534f4e00 1b000000 02 3000 08000000 617765736f6d6500 10 3100 c2070000 00 00"
    [ ("BSON", Array [ String "awesome"; Int 1986 ]) ];
  is "old binary" "13000000 05 7800 06000000 02 02000000 ffff 00" [ ("x", Binary { subtype = 2; data = "\255\255" }) ]

(* from the driver specifications, tests/decimal128-1.json *)
let%test_unit "decimals" =
  List.iter
    (fun (bytes, text) ->
      let d = Option.get (Decimal.of_string text) in
      check_eq text ~show:to_hex ~expected:(hex bytes) ~got:(Codec.decimal_bytes d);
      check_eq (text ^ " back") ~show:Bson.to_string ~expected:(Bson.doc [ ("d", Decimal128 text) ]) ~got:(round (Bson.doc [ ("d", Decimal128 text) ])))
    [ ("00000000000000000000000000004030", "0"); ("000000000000000000000000000040b0", "-0"); ("01000000000000000000000000003e30", "0.1");
      ("d2040000000000000000000000003430", "0.001234"); ("0000000000000000000000000000007c", "NaN");
      ("00000000000000000000000000000078", "Infinity"); ("000000000000000000000000000000f8", "-Infinity");
      ("f2af967ed05c82de3297ff6fde3cfc2f", "0.1234567890123456789012345678901234");
      ("ffffffff638e8d37c087adbe09edff5f", "9.999999999999999999999999999999999E+6144");
      ("01000000000000000000000000000000", "1E-6176"); ("0000000000000000000000000000fe5f", "0E+6111") ]

let%test_unit "an integer beyond 32 bits comes back as an int64" =
  check "large" (Bson.same (Bson.doc [ ("a", Int64 5_000_000_000L) ]) (round (Bson.doc [ ("a", Int 5_000_000_000) ])))

let%test_unit "documents put together from encoded ones" =
  let a = Bson.doc [ ("a", Int 1) ] and b = Bson.doc [ ("b", Bson.str "x") ] in
  let got = Codec.assemble [ ("cursor", Parts [ ("firstBatch", Raws [ Codec.encode a; Codec.encode b ]); ("id", Value (Int64 0L)) ]); ("o", Raw (Codec.encode a)) ] in
  check_eq "the same as encoded in one go" ~show:to_hex ~got
    ~expected:(Codec.encode (Bson.doc [ ("cursor", Bson.doc [ ("firstBatch", Array [ a; b ]); ("id", Int64 0L) ]); ("o", a) ]))

let%test_unit "only the wanted fields" =
  let d = Codec.encode (Bson.doc [ ("a", Int 1); ("ab", Int 2); ("b", Bson.doc [ ("a", Int 3) ]); ("c", Int 4) ]) in
  check_eq "in the order of the document" ~show:Bson.to_string ~expected:(Bson.doc [ ("ab", Int 2); ("c", Int 4) ]) ~got:(Codec.decode_fields [ "c"; "ab"; "none" ] d)

(* every truncation and every changed byte: an answer or Malformed, nothing else *)
let%test_unit "made up bytes do no harm" =
  let good = Codec.encode (Bson.doc every) in
  let try_ s = match Codec.decode s with _ -> () | exception Codec.Malformed _ -> () in
  for n = 0 to String.length good - 1 do
    check_raises "cut short" (function Codec.Malformed _ -> true | _ -> false) (fun () -> Codec.decode (String.sub good 0 n))
  done;
  for i = 0 to String.length good - 1 do
    List.iter (fun c -> let b = Bytes.of_string good in Bytes.set b i c; try_ (Bytes.to_string b)) [ '\000'; '\001'; '\127'; '\255'; Char.chr (Char.code good.[i] lxor 5) ]
  done;
  let nested = List.fold_left (fun d _ -> Bson.doc [ ("a", d) ]) (Bson.doc []) (List.init 5000 Fun.id) in
  check_raises "a well too deep" (function Codec.Malformed _ -> true | _ -> false) (fun () -> round nested)

let%test_unit "what the bytes say has to be so" =
  let refused what bytes =
    check_raises what (function Codec.Malformed _ -> true | _ -> false) (fun () -> Codec.decode bytes)
  in
  let good = Codec.encode (Bson.doc [ ("b", Bson.Bool true) ]) in
  refused "a boolean of 2" (String.map (fun c -> if c = '\001' then '\002' else c) good);
  refused "more than one document" (good ^ "rest");
  let old = Codec.encode (Bson.doc [ ("x", Bson.Binary { subtype = 2; data = "ab" }) ]) in
  check "an old binary" (Codec.decode old = Bson.doc [ ("x", Bson.Binary { subtype = 2; data = "ab" }) ]);
  refused "with two lengths" (String.mapi (fun i c -> if i = 12 then '\003' else c) old);
  let regex options = Codec.encode (Bson.doc [ ("r", Bson.Regex { pattern = "a"; options }) ]) in
  check "options in order" (regex "xim" = regex "imx")

let () = exit (run ())
