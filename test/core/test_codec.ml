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

let%test_unit "an ObjectId has 24 hexadecimal digits, small or large" =
  let id = "0123456789abcdefABCDEF01" in
  let is what expected got = check_eq what ~show:to_hex ~expected:(hex (String.lowercase_ascii expected)) ~got in
  is "its bytes" id (Codec.object_id_bytes id);
  is "and some before them" ("07ff" ^ id) (Codec.object_id_bytes ~before:"\007\255" id);
  let is_refused id = match Codec.object_id_bytes id with _ -> false | exception Invalid_argument _ -> true in
  check "not 24" (List.for_all is_refused [ ""; String.sub id 0 23; id ^ "0" ]);
  for at = 0 to 23 do
    for c = 0 to 255 do
      let c = Char.chr c in
      let is_digit = match c with '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true | _ -> false in
      if is_refused (String.mapi (fun i own -> if i = at then c else own) id) = is_digit then fail (Printf.sprintf "%C at %d" c at)
    done
  done

let%test_unit "an integer beyond 32 bits comes back as an int64" =
  check "large" (Bson.same (Bson.doc [ ("a", Int64 5_000_000_000L) ]) (round (Bson.doc [ ("a", Int 5_000_000_000) ])))

let%test_unit "documents put together from encoded ones" =
  let a = Bson.doc [ ("a", Int 1) ] and b = Bson.doc [ ("b", Bson.str "x") ] in
  let got = Codec.assemble [ ("cursor", Parts [ ("firstBatch", Raws [ Codec.encode a; Codec.encode b ]); ("id", Value (Int64 0L)) ]); ("o", Raw (Codec.encode a)) ] in
  check_eq "the same as encoded in one go" ~show:to_hex ~got
    ~expected:(Codec.encode (Bson.doc [ ("cursor", Bson.doc [ ("firstBatch", Array [ a; b ]); ("id", Int64 0L) ]); ("o", a) ]))

let%test_unit "an array that is elsewhere has its place, and all lengths count it" =
  let docs = [ Codec.encode (Bson.doc [ ("a", Int 1) ]); Codec.encode (Bson.doc []) ] in
  let around array =
    [ ("x", Codec.Parts [ ("y", Value (Int 1)) ]); ("c", Parts [ ("d", Parts [ ("e", array); ("f", Value Null) ]) ]); ("g", Value (Int 2)); ("h", array) ]
  in
  let elements = "\0030\000" ^ List.hd docs ^ "\0031\000" ^ List.nth docs 1 in
  let whole, until, none = Codec.assemble_after 3 (around (Raws docs)) in
  let bytes, last, apart = Codec.assemble_after 3 (around (Apart { documents = 2; size = String.length elements; pieces = [] })) in
  let rec joined from = function
    | [] -> Bytes.sub_string bytes from (last - from)
    | (at, _) :: rest -> Bytes.sub_string bytes from (at - from) ^ elements ^ joined at rest
  in
  check "two places" (none = [] && List.length apart = 2);
  check_eq "the same as with it" ~show:to_hex ~expected:(Bytes.sub_string whole 3 (until - 3)) ~got:(joined 3 apart)

let%test_unit "only the wanted fields" =
  let d = Codec.encode (Bson.doc [ ("a", Int 1); ("ab", Int 2); ("b", Bson.doc [ ("a", Int 3) ]); ("c", Int 4) ]) in
  check_eq "in the order of the document" ~show:Bson.to_string ~expected:(Bson.doc [ ("ab", Int 2); ("c", Int 4) ]) ~got:(Codec.decode_fields [ "c"; "ab"; "none" ] d);
  let twice = Bson.doc [ ("a", Int 1); ("a", Int 2); ("b", Int 3) ] in
  check_eq "a name that comes twice hides no other" ~show:Bson.to_string ~expected:twice ~got:(Codec.decode_fields [ "a"; "b" ] (Codec.encode twice))

let malformed = function Codec.Malformed _ -> true | _ -> false
let too_deep = function Refused.Refused (15, _) -> true | _ -> false

(* a document of so many levels, itself included *)
let levels n = List.fold_left (fun d _ -> Bson.doc [ ("a", d) ]) (Bson.doc [ ("x", Int 1) ]) (List.init (n - 1) Fun.id)

let%test_unit "what is written has 200 levels at the most, and can be read again" =
  check "200" (round (levels 200) = levels 200);
  check_raises "201" too_deep (fun () -> Codec.encode (levels 201));
  let in_a_message n = Codec.assemble [ ("find", Value (Bson.str "c")); ("filter", Value (levels n)) ] in
  check "a message has them beside the outermost" (Bson.get (Codec.decode (in_a_message 200)) "filter" = Some (levels 200));
  let way = "filter" ^ String.concat "" (List.init 200 (fun _ -> ".a")) in
  let why = Printf.sprintf "BSONObj exceeds maximum nested object depth in element with field name '%s' in object with unknown _id" way in
  check_raises "and it is said where there are more" (( = ) (Refused.Refused (15, why))) (fun () -> Codec.decode_at (in_a_message 201) 0);
  check_raises "a well" too_deep (fun () -> Codec.decode (in_a_message 100_000))

let%test_unit "a value that is in it more often than there is room" =
  let twice v = Bson.doc [ ("a", v); ("b", v) ] in
  let large = List.fold_left (fun v _ -> twice v) (Bson.str "x") (List.init 100 Fun.id) in
  let too_large = function Refused.Refused (10334, _) -> true | _ -> false in
  check_raises "written" too_large (fun () -> Codec.encode large);
  check_raises "measured" too_large (fun () -> Codec.length large)

(* every truncation, every changed byte, and what has nothing of a document: an answer or one of the two refusals *)
let%test_unit "made up bytes do no harm" =
  let good = Codec.encode (Bson.doc every) in
  let try_ s =
    List.iter
      (fun read -> match read s with (_ : Bson.t) -> () | exception e when malformed e || too_deep e -> ())
      [ Codec.decode; (fun s -> fst (Codec.decode_at s 0)); Codec.decode_fields [ "timestamp"; "x" ] ]
  in
  for n = 0 to String.length good - 1 do
    check_raises "cut short" malformed (fun () -> Codec.decode (String.sub good 0 n))
  done;
  for i = 0 to String.length good - 1 do
    List.iter (fun c -> let b = Bytes.of_string good in Bytes.set b i c; try_ (Bytes.to_string b)) [ '\000'; '\001'; '\127'; '\128'; '\255'; Char.chr (Char.code good.[i] lxor 5) ]
  done;
  let random = Random.State.make [| 7 |] in
  let any n = Random.State.int random n in
  for _ = 1 to 20_000 do
    let b = if any 4 = 0 then Bytes.init (5 + any 60) (fun _ -> Char.chr (any 256)) else Bytes.of_string good in
    (* four bytes at once make another length *)
    for _ = 0 to any 3 do Bytes.set_int32_le b (any (Bytes.length b - 4)) (Int32.of_int (match any 4 with 0 -> -any 100 | 1 -> any 100 | 2 -> min_int | _ -> Random.State.bits random)) done;
    if any 2 = 0 then Bytes.set_int32_le b 0 (Int32.of_int (Bytes.length b));
    try_ (Bytes.to_string b)
  done

let%test_unit "a length below zero" =
  let of_type tag n =
    let b = Bytes.make 40 '\000' in
    Bytes.set_int32_le b 0 40l;
    Bytes.blit_string (tag ^ "a") 0 b 4 2;
    Bytes.set_int32_le b 7 n;
    Bytes.to_string b
  in
  List.iter
    (fun tag -> List.iter (fun n -> check_raises (Printf.sprintf "%S %ld" tag n) malformed (fun () -> Codec.decode (of_type tag n))) [ -1l; -4l; -5l; -20l; Int32.min_int ])
    [ "\002"; "\003"; "\004"; "\005"; "\013"; "\014"; "\015" ]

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
