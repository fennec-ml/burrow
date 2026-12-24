(* Extended-JSON codec: round-trips (by numeric-aware Bson.equal), the canonical wire forms, relaxed
   parsing, non-finite floats, find-style arrays, and malformed-input handling.
   Foldered (not inline) because bson_json is in browser closures (pulse/live/client) — inline
   registrations would compile into the bundle; see mongo/test/test_mongo.ml for the rule. *)

module BJ = Ejson
module B = Bson

let rt b = BJ.of_string (BJ.to_string b)
let eq b = B.equal b (rt b)

let%test "round-trips scalars, including numeric type/precision" =
  List.for_all eq
    [ B.Null; B.Bool true; B.Bool false;
      B.Int 0; B.Int 42; B.Int (-7); B.Int 2147483647; B.Int (-2147483648);
      B.Int 5_000_000_000 (* > int32 → int64 on the wire, still numeric-equal *);
      B.Int64 0L; B.Int64 9223372036854775807L; B.Int64 (-9223372036854775808L);
      B.Float 0.0; B.Float 4.5; B.Float (-3.25); B.Float 1e300;
      B.String ""; B.String "h\195\169llo \240\159\166\138 \"q\" \n\ttab";
      B.Object_id (String.make 24 'a');
      B.Date 0L; B.Date 1700000000000L;
      B.Decimal128 "1.5"; B.Decimal128 "-0.00010";
      B.Code "function(){}"; B.Symbol "sym"; B.Min_key; B.Max_key ]

let%test "round-trips composite + special types" =
  List.for_all eq
    [ B.doc [ ("a", B.int 1); ("b", B.str "x"); ("c", B.array [ B.int 1; B.bool true; B.Null ]) ];
      B.doc [ ("nested", B.doc [ ("deep", B.array [ B.doc [ ("k", B.int 9) ] ]) ]) ];
      B.array []; B.doc [];
      B.Timestamp { t = 1700000000; i = 3 };
      B.Binary { subtype = 0; data = "hello" };
      B.Regex { pattern = "^ab.*"; options = "i" };
      B.Code_with_scope ("return x", [ ("x", B.int 5) ]) ]

let%test "non-finite floats survive via canonical tokens" =
  (match rt (B.Float infinity) with B.Float f -> f = infinity | _ -> false)
  && (match rt (B.Float neg_infinity) with B.Float f -> f = neg_infinity | _ -> false)
  && match rt (B.Float nan) with B.Float f -> Float.is_nan f | _ -> false

let%test "emits canonical wrapped forms exactly" =
  BJ.to_string (B.int 42) = {|{"$numberInt":"42"}|}
  && BJ.to_string (B.Int64 7L) = {|{"$numberLong":"7"}|}
  && List.map (fun f -> BJ.to_string (B.Float f)) [ 5.; -0.; 0.1; 1.5e300 ]
     = [ {|{"$numberDouble":"5.0"}|}; {|{"$numberDouble":"-0.0"}|}; {|{"$numberDouble":"0.1"}|}; {|{"$numberDouble":"1.5e+300"}|} ]
  && BJ.to_string (B.Decimal128 "1.5") = {|{"$numberDecimal":"1.5"}|}
  && BJ.to_string (B.Object_id "abc") = {|{"$oid":"abc"}|}
  && BJ.to_string (B.str "hi") = {|"hi"|}

let%test "reads JSON's own numbers, and a date as Meteor has it" =
  BJ.of_string "42" = B.Int 42 && BJ.of_string "4.5" = B.Float 4.5 && BJ.of_string {|{"$date":1700000000000}|} = B.Date 1700000000000L

let%test "a date is text of ISO 8601" =
  let date s = match BJ.of_string (Printf.sprintf {|{"$date":"%s"}|} s) with B.Date ms -> Some ms | _ | (exception Json.Parse_error _) -> None in
  List.for_all (fun s -> date s = Some 1772600767089L)
    [ "2026-03-04T05:06:07.089Z"; "2026-03-04T05:06:07.0899Z"; "2026-03-04T05:06:07.089"; "2026-03-04T06:06:07.089+01:00"; "2026-03-03T23:36:07.089-0530";
      "2026-03-04T06:06:07.089+01" ]
  && List.map date [ "2026-03-04T05:06:07Z"; "2026-03-04T05:06Z"; "2026-03-04"; "1969-12-31T23:59:59.9Z"; "0001-01-01T00:00:00Z" ]
     = [ Some 1772600767000L; Some 1772600760000L; Some 1772582400000L; Some (-100L); Some (-62135596800000L) ]
  && List.for_all (fun s -> date s = None)
       [ ""; "2026"; "March 4, 2026"; "2026-3-4"; "2026-02-29"; "2026-03-04 05:06:07Z"; "2026-03-04T05"; "2026-03-04T24:00Z"; "2026-03-04T05:06:07.Z";
         "2026-03-04T05:06:07ZZ"; "2026-03-04T05:06+1"; "2026-03-04T05:06+25:00" ]

let%test "the order of the names inside does not matter, and older forms are known" =
  List.for_all (fun (text, v) -> BJ.of_string text = v)
    [ ({|{"$binary":{"subType":"04","base64":"AAEC"}}|}, B.Binary { subtype = 4; data = "\000\001\002" });
      ({|{"$binary":"AAEC","$type":"0"}|}, B.Binary { subtype = 0; data = "\000\001\002" });
      ({|{"$uuid":"73ffd264-44b3-4c69-90e8-e7d1dfc035d4"}|}, B.Binary { subtype = 4; data = "s\255\210dD\179Li\144\232\231\209\223\1925\212" });
      ({|{"$regularExpression":{"options":"mi","pattern":"^a"}}|}, B.Regex { pattern = "^a"; options = "im" });
      ({|{"$regex":"^a","$options":"i"}|}, B.Regex { pattern = "^a"; options = "i" });
      ({|{"$timestamp":{"i":3,"t":5}}|}, B.Timestamp { t = 5; i = 3 });
      ({|{"$scope":{"n":1},"$code":"f"}|}, B.Code_with_scope ("f", [ ("n", B.int 1) ]));
      ({|{"$undefined":true}|}, B.Null);
      ({|{"$dbPointer":{"$ref":"a.b","$id":{"$oid":"507f1f77bcf86cd799439011"}}}|},
       B.doc [ ("$ref", B.str "a.b"); ("$id", B.Object_id "507f1f77bcf86cd799439011") ]) ]

let%test "what is misshapen is refused, for it would become another value without a word" =
  List.for_all (fun text -> BJ.of_string_opt text = None)
    [ {|{"$numberInt":42}|}; {|{"$numberInt":"2147483648"}|}; {|{"$numberInt":"4.5"}|}; {|{"$numberInt":""}|}; {|{"$numberInt":"0x1f"}|};
      {|{"$numberInt":"42","also":1}|}; {|{"$numberLong":"9223372036854775808"}|}; {|{"$numberLong":"1_000"}|}; {|{"$numberDouble":"five"}|};
      {|{"$numberDouble":"0x1p3"}|}; {|{"$numberDouble":"inf"}|}; {|{"$numberDecimal":"1.5.1"}|};
      {|{"$numberDecimal":"1.2345678901234567890123456789012345"}|}; {|{"$oid":"507f"}|}; {|{"$date":"soon"}|}; {|{"$date":true}|};
      {|{"$binary":{"base64":"AAEC"}}|}; {|{"$binary":{"base64":"A*EC","subType":"00"}}|}; {|{"$binary":{"base64":"AAEC","subType":"100"}}|};
      {|{"$uuid":"73ffd264"}|}; {|{"$regularExpression":{"pattern":"a"}}|}; {|{"$regularExpression":{"pattern":"a\u0000","options":""}}|};
      {|{"$timestamp":{"t":"5","i":3}}|}; {|{"$timestamp":{"t":-1,"i":3}}|}; {|{"$timestamp":{"t":4294967296,"i":3}}|}; {|{"$code":5}|};
      {|{"$code":"f","$scope":5}|}; {|{"$minKey":0}|}; {|{"$maxKey":true}|}; {|{"a\u0000b":1}|} ]

let%test "what is wrong, and where" =
  let why text = match BJ.of_string text with _ -> "" | exception Json.Parse_error why -> why in
  List.for_all (fun (text, said) -> why text = said)
    [ ("{name: 1}", "expected a name in double quotes at 1"); ({|{"a": 1,}|}, "expected a name in double quotes at 8"); ("{'a': 1}", "expected a name in double quotes at 1");
      ({|{"a" 1}|}, "expected : at 5"); ({|{"a": x}|}, "expected a value at 6"); ({|{"a": 1|}, "expected , or } at 7, where the text ends");
      ("", "expected a value at 0, where the text ends"); ({|{"$oid":"507f"}|}, "malformed $oid in extended JSON") ]

let%test "a name of a selector's is left alone" =
  List.for_all (fun v -> eq v && BJ.of_string (BJ.to_relaxed_string v) = v)
    [ B.doc [ ("$type", B.str "int") ]; B.doc [ ("$regex", B.str "^a") ]; B.doc [ ("$ref", B.str "users"); ("$id", B.int 1) ] ]

let%test "list_of_string reads a find-style array of documents" =
  BJ.list_of_string {|[{"_id":"a"},{"x":{"$numberInt":"1"}}]|} = [ B.doc [ ("_id", B.str "a") ]; B.doc [ ("x", B.int 1) ] ]

let%test "of_string_opt returns None on malformed input, Some on valid" =
  BJ.of_string_opt "{bad" = None

(* ── the relaxed dialect (what an HTTP API answers with) ── *)

let%test "relaxed: ints and finite doubles are plain JSON numbers" =
  BJ.to_relaxed_string (B.int 401) = "401"
  && BJ.to_relaxed_string (B.Int64 7L) = "7"
  && BJ.to_relaxed_string (B.doc [ ("status", B.int 404); ("pi", B.Float 1.5) ]) = {|{"status":404,"pi":1.5}|}
  && BJ.to_relaxed_string (B.Array [ B.int 1; B.int 2 ]) = "[1,2]"

let%test "relaxed: strings/bools/null unchanged; nesting stays relaxed" =
  BJ.to_relaxed_string (B.doc [ ("a", B.doc [ ("n", B.int 1) ]); ("ok", B.bool true); ("x", B.Null) ])
  = {|{"a":{"n":1},"ok":true,"x":null}|}

let%test "relaxed: precision stays honest — a beyond-2^53 int keeps the wrapped form" =
  let big = 9007199254740993L (* 2^53 + 1: not float-exact *) in
  BJ.to_relaxed_string (B.Int64 big) = {|{"$numberLong":"9007199254740993"}|}
  && BJ.to_relaxed_string (B.Float infinity) = {|{"$numberDouble":"Infinity"}|}

let%test "relaxed: a date is text in the years 1970 to 9999, with milliseconds only where there are some" =
  let date ms = BJ.to_relaxed_string (B.Date ms) in
  date 0L = {|{"$date":"1970-01-01T00:00:00Z"}|}
  && date 1500L = {|{"$date":"1970-01-01T00:00:01.500Z"}|}
  && date 253402300799999L = {|{"$date":"9999-12-31T23:59:59.999Z"}|}
  && date (-1L) = {|{"$date":{"$numberLong":"-1"}}|}
  && date 253402300800000L = {|{"$date":{"$numberLong":"253402300800000"}}|}
  && BJ.of_string (date 1500L) = B.Date 1500L
  && BJ.to_relaxed_string (B.Code_with_scope ("f", [ ("at", B.Date 0L); ("n", B.int 1) ]))
     = {|{"$code":"f","$scope":{"at":{"$date":"1970-01-01T00:00:00Z"},"n":1}}|}

let%test "relaxed: a double has as few digits as say which it is" = BJ.to_relaxed_string (B.Array [ B.Float 0.1; B.Float (1. /. 3.) ]) = "[0.1,0.3333333333333333]"

let%test "relaxed: non-scalar $-types stay canonical (still valid extended-JSON input)" =
  BJ.to_relaxed_string (B.Object_id "abc") = {|{"$oid":"abc"}|}
  && (match BJ.of_string (BJ.to_relaxed_string (B.doc [ ("n", B.int 2) ])) with
     | B.Document [ ("n", B.Int 2) ] -> true
     | _ -> false)

let%test "relaxed round-trips through of_string (numbers come back as ints)" =
  match BJ.of_string (BJ.to_relaxed_string (B.doc [ ("clicks", B.int 0) ])) with
  | B.Document [ ("clicks", B.Int 0) ] -> true
  | _ -> false
  && BJ.of_string_opt "42 garbage" = None
  && match BJ.of_string_opt "{}" with Some (B.Document []) -> true | _ -> false
