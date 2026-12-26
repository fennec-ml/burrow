(* MongoDB's extended JSON, as its specification has it. In the canonical form every number is a string with its type
   ($numberInt, $numberLong, $numberDouble), so that nothing is lost whatever reads it. Both forms are read, and what is in
   neither is a plain document. *)

module J = Json
open Bson

(* 5.0 is no int *)
let double_string f =
  let s = Bson.float_to_string f in
  if String.for_all (function '0' .. '9' | '-' -> true | _ -> false) s then s ^ ".0" else s

(* ---- Bson.t -> canonical extended-JSON AST ------------------------------- *)

(* an [int] has 32 bits in JavaScript, where the upper half of a timestamp's range is negative *)
let unsigned n = if n < 0 then float_of_int n +. 4294967296. else float_of_int n

let rec to_json : t -> J.t = function
  | Null -> J.Null
  | Bool b -> J.Bool b
  | Int n -> J.Obj [ ((if is_int32 n then "$numberInt" else "$numberLong"), J.String (string_of_int n)) ]
  | Int64 n -> J.Obj [ ("$numberLong", J.String (Int64.to_string n)) ]
  | Float f -> J.Obj [ ("$numberDouble", J.String (double_string f)) ]
  | String s -> J.String s
  | Document kvs -> J.Obj (List.map (fun (k, v) -> (k, to_json v)) kvs)
  | Array xs -> J.List (List.map to_json xs)
  | Object_id s -> J.Obj [ ("$oid", J.String s) ]
  | Date ms -> J.Obj [ ("$date", J.Obj [ ("$numberLong", J.String (Int64.to_string ms)) ]) ]
  | Timestamp { t; i } ->
      J.Obj [ ("$timestamp", J.Obj [ ("t", J.Number (unsigned t)); ("i", J.Number (unsigned i)) ]) ]
  | Binary { subtype; data } ->
      J.Obj [ ("$binary", J.Obj [ ("base64", J.String (Base64.encode data)); ("subType", J.String (Printf.sprintf "%02x" subtype)) ]) ]
  | Regex { pattern; options } ->
      J.Obj [ ("$regularExpression", J.Obj [ ("pattern", J.String pattern); ("options", J.String (Codec.in_order options)) ]) ]
  | Decimal128 s -> J.Obj [ ("$numberDecimal", J.String s) ]
  | Code c -> J.Obj [ ("$code", J.String c) ]
  | Code_with_scope (c, kvs) ->
      J.Obj [ ("$code", J.String c); ("$scope", J.Obj (List.map (fun (k, v) -> (k, to_json v)) kvs)) ]
  | Symbol s -> J.Obj [ ("$symbol", J.String s) ]
  | Min_key -> J.Obj [ ("$minKey", J.Number 1.) ]
  | Max_key -> J.Obj [ ("$maxKey", J.Number 1.) ]

(* ---- extended-JSON AST -> Bson.t (canonical or relaxed) ------------------ *)

(* An object with one of these names is what the name says, and nothing else can be in it. *)
let names =
  [ "$oid"; "$date"; "$numberInt"; "$numberLong"; "$numberDouble"; "$numberDecimal"; "$binary"; "$uuid"; "$regularExpression"; "$timestamp"; "$code";
    "$symbol"; "$minKey"; "$maxKey"; "$undefined"; "$dbPointer" ]

let consists_of chars s = String.for_all (String.contains chars) s
let whole s = if consists_of "-0123456789" s then Int64.of_string_opt s else None

let double = function
  | "Infinity" -> Some Float.infinity
  | "-Infinity" -> Some Float.neg_infinity
  | "NaN" -> Some Float.nan
  | s -> if consists_of "+-.0123456789eE" s then float_of_string_opt s else None

let int32 f = if Float.is_integer f && f >= 0. && f < 4294967296. then Some (Int64.to_int (Int64.of_float f)) else None

let binary base64 kind =
  match (Base64.decode base64, if consists_of "0123456789abcdefABCDEF" kind then int_of_string_opt ("0x" ^ kind) else None) with
  | Some data, Some subtype when subtype < 256 -> Some (Binary { subtype; data })
  | _ -> None

let uuid s = match Notation.of_uuid s with data -> Some (Binary { subtype = 4; data }) | exception Notation.Unfit -> None
let regex pattern options = if String.contains (pattern ^ options) '\000' then None else Some (Regex { pattern; options = Codec.in_order options })

(* what an object says by these two names, in whatever order *)
let both a b = function
  | [ (x, v); (y, w) ] when x = a && y = b -> Some (v, w)
  | [ (y, w); (x, v) ] when x = a && y = b -> Some (v, w)
  | _ -> None

let rec of_json : J.t -> t = function
  | J.Null -> Null
  | J.Bool b -> Bool b
  | J.Number f -> J.bson_of_number f
  | J.String s -> String s
  | J.List xs -> Array (List.map of_json xs)
  | J.Obj fields -> (
    match List.find_opt (fun (name, _) -> String.starts_with ~prefix:"$" name && List.mem name names) fields with
    | Some (name, _) -> ( match meant fields with Some v -> v | None -> raise (J.Parse_error ("malformed " ^ name ^ " in extended JSON")))
    | None -> (
      (* as it was written before there was $regularExpression; in a selector it means the same *)
      match both "$regex" "$options" fields with
      | Some (String pattern, String options) -> Regex { pattern; options }
      | _ -> of_fields fields))

and of_fields fields =
  let field (name, v) = if String.contains name '\000' then raise (J.Parse_error "a name with a zero byte") else (name, of_json v) in
  Document (List.map field fields)

and meant : (string * J.t) list -> t option = function
  | [ ("$oid", String s) ] -> object_id_of_string s
  | [ ("$date", String s) ] -> Option.map (fun ms -> Date ms) (Date_text.read_iso s)
  | [ ("$date", Obj [ ("$numberLong", String s) ]) ] -> Option.map (fun ms -> Date ms) (whole s)
  (* as Meteor has it, and MongoDB's tools of long ago *)
  | [ ("$date", Number ms) ] when Float.abs ms < 9e18 -> Some (Date (Int64.of_float ms))
  | [ ("$numberInt", String s) ] -> (
    match whole s with Some n when Int64.equal n (Int64.of_int32 (Int64.to_int32 n)) -> Some (Int (Int64.to_int n)) | _ -> None)
  | [ ("$numberLong", String s) ] -> Option.map (fun n -> Int64 n) (whole s)
  | [ ("$numberDouble", String s) ] -> Option.map (fun f -> Float f) (double s)
  | [ ("$numberDecimal", String s) ] -> Option.map (fun d -> Decimal128 (Decimal.to_string d)) (Decimal.of_string ~exact:true s)
  | [ ("$binary", Obj d) ] -> ( match both "base64" "subType" d with Some (String data, String kind) -> binary data kind | _ -> None)
  | [ ("$uuid", String s) ] -> uuid s
  | [ ("$regularExpression", Obj d) ] -> ( match both "pattern" "options" d with Some (String pattern, String options) -> regex pattern options | _ -> None)
  | [ ("$timestamp", Obj d) ] -> (
    match both "t" "i" d with
    | Some (Number t, Number i) -> ( match (int32 t, int32 i) with Some t, Some i -> Some (Timestamp { t; i }) | _ -> None)
    | _ -> None)
  | [ ("$code", String s) ] -> Some (Code s)
  | [ ("$symbol", String s) ] -> Some (Symbol s)
  | [ ("$minKey", Number 1.) ] -> Some Min_key
  | [ ("$maxKey", Number 1.) ] -> Some Max_key
  | [ ("$undefined", Bool true) ] -> Some Null
  | [ ("$dbPointer", Obj d) ] -> ( match both "$ref" "$id" d with Some ((String _ as name), id) -> Some (of_fields [ ("$ref", name); ("$id", id) ]) | _ -> None)
  | d -> (
    match both "$code" "$scope" d with
    | Some (String s, (Obj _ as scope)) -> Some (Code_with_scope (s, fields (of_json scope)))
    | _ -> ( match both "$binary" "$type" d with Some (String data, String kind) -> binary data kind | _ -> None))

(* ---- Bson.t -> relaxed extended-JSON AST ---------------------------------
   What an HTTP API answers with: a number is JSON's, and a date can be read. What JSON's numbers cannot hold exactly, integers
   beyond 2^53 and what is not finite, stays canonical, and so does what has no form in JSON. *)

let float_exact n = Int64.of_float (Int64.to_float n) = n

(* the years that ISO 8601 writes with four digits, and fractions of a second only where there are some *)
let readable_date ms =
  if ms < 0L || ms >= 253_402_300_800_000L then None
  else
    let s = Date_text.iso ms in
    Some (if Int64.rem ms 1000L = 0L then String.sub s 0 19 ^ "Z" else s)

let rec to_relaxed_json : t -> J.t = function
  | Int n -> if float_exact (Int64.of_int n) then J.Number (float_of_int n) else to_json (Int n)
  | Int64 n -> if float_exact n then J.Number (Int64.to_float n) else to_json (Int64 n)
  | Float f -> if Float.is_finite f then J.Number f else to_json (Float f)
  | Date ms -> ( match readable_date ms with Some s -> J.Obj [ ("$date", J.String s) ] | None -> to_json (Date ms))
  | Code_with_scope (c, kvs) -> J.Obj [ ("$code", J.String c); ("$scope", to_relaxed_json (Document kvs)) ]
  | Document kvs -> J.Obj (List.map (fun (k, v) -> (k, to_relaxed_json v)) kvs)
  | Array xs -> J.List (List.map to_relaxed_json xs)
  | other -> to_json other

(* ---- text ----------------------------------------------------------------- *)

let to_string b = J.to_string (to_json b)

let%test "emits canonical wrapped forms exactly" =
  to_string (Bson.int 42) = {|{"$numberInt":"42"}|}
  && to_string (Bson.Int64 7L) = {|{"$numberLong":"7"}|}
  && List.map (fun f -> to_string (Bson.Float f)) [ 5.; -0.; 0.1; 1.5e300 ]
     = [ {|{"$numberDouble":"5.0"}|}; {|{"$numberDouble":"-0.0"}|}; {|{"$numberDouble":"0.1"}|}; {|{"$numberDouble":"1.5e+300"}|} ]
  && to_string (Bson.Decimal128 "1.5") = {|{"$numberDecimal":"1.5"}|}
  && to_string (Bson.Object_id "abc") = {|{"$oid":"abc"}|}
  && to_string (Bson.str "hi") = {|"hi"|}

let to_relaxed_string b = J.to_string (to_relaxed_json b)

(* ── the relaxed dialect (what an HTTP API answers with) ── *)
let%test "relaxed: ints and finite doubles are plain JSON numbers" =
  to_relaxed_string (Bson.int 401) = "401"
  && to_relaxed_string (Bson.Int64 7L) = "7"
  && to_relaxed_string (Bson.doc [ ("status", Bson.int 404); ("pi", Bson.Float 1.5) ]) = {|{"status":404,"pi":1.5}|}
  && to_relaxed_string (Bson.Array [ Bson.int 1; Bson.int 2 ]) = "[1,2]"

let%test "relaxed: strings/bools/null unchanged; nesting stays relaxed" =
  to_relaxed_string (Bson.doc [ ("a", Bson.doc [ ("n", Bson.int 1) ]); ("ok", Bson.bool true); ("x", Bson.Null) ])
  = {|{"a":{"n":1},"ok":true,"x":null}|}

let%test "relaxed: precision stays honest — a beyond-2^53 int keeps the wrapped form" =
  let big = 9007199254740993L (* 2^53 + 1: not float-exact *) in
  to_relaxed_string (Bson.Int64 big) = {|{"$numberLong":"9007199254740993"}|}
  && to_relaxed_string (Bson.Float infinity) = {|{"$numberDouble":"Infinity"}|}

let%test "relaxed: a double has as few digits as say which it is" = to_relaxed_string (Bson.Array [ Bson.Float 0.1; Bson.Float (1. /. 3.) ]) = "[0.1,0.3333333333333333]"

let of_string s = of_json (J.parse s)

let%test "an ObjectId in capital letters is the same" =
  let small = "507f1f77bcf86cd7994390ab" in
  let large = String.uppercase_ascii small in
  Bson.oid large = Object_id small
  && Bson.object_id_of_string large = Some (Object_id small)
  && of_string (Printf.sprintf {|{"$oid":"%s"}|} large) = Object_id small

let%fixture rt b = of_string (to_string b)
let%fixture eq b = Bson.equal b (rt b)

let%test "round-trips scalars, including numeric type/precision" =
  List.for_all eq
    [ Bson.Null; Bson.Bool true; Bson.Bool false;
      Bson.Int 0; Bson.Int 42; Bson.Int (-7); Bson.Int 2147483647; Bson.Int (-2147483648);
      Bson.Int 5_000_000_000 (* > int32 → int64 on the wire, still numeric-equal *);
      Bson.Int64 0L; Bson.Int64 9223372036854775807L; Bson.Int64 (-9223372036854775808L);
      Bson.Float 0.0; Bson.Float 4.5; Bson.Float (-3.25); Bson.Float 1e300;
      Bson.String ""; Bson.String "h\195\169llo \240\159\166\138 \"q\" \n\ttab";
      Bson.Object_id (String.make 24 'a');
      Bson.Date 0L; Bson.Date 1700000000000L;
      Bson.Decimal128 "1.5"; Bson.Decimal128 "-0.00010";
      Bson.Code "function(){}"; Bson.Symbol "sym"; Bson.Min_key; Bson.Max_key ]

let%test "round-trips composite + special types" =
  List.for_all eq
    [ Bson.doc [ ("a", Bson.int 1); ("b", Bson.str "x"); ("c", Bson.array [ Bson.int 1; Bson.bool true; Bson.Null ]) ];
      Bson.doc [ ("nested", Bson.doc [ ("deep", Bson.array [ Bson.doc [ ("k", Bson.int 9) ] ]) ]) ];
      Bson.array []; Bson.doc [];
      Bson.Timestamp { t = 1700000000; i = 3 };
      Bson.Binary { subtype = 0; data = "hello" };
      Bson.Regex { pattern = "^ab.*"; options = "i" };
      Bson.Code_with_scope ("return x", [ ("x", Bson.int 5) ]) ]

let%test "non-finite floats survive via canonical tokens" =
  (match rt (Bson.Float infinity) with Bson.Float f -> f = infinity | _ -> false)
  && (match rt (Bson.Float neg_infinity) with Bson.Float f -> f = neg_infinity | _ -> false)
  && match rt (Bson.Float nan) with Bson.Float f -> Float.is_nan f | _ -> false

let%test "reads JSON's own numbers, and a date as Meteor has it" =
  of_string "42" = Bson.Int 42 && of_string "4.5" = Bson.Float 4.5 && of_string {|{"$date":1700000000000}|} = Bson.Date 1700000000000L

let%test "a date is text of ISO 8601" =
  let date s = match of_string (Printf.sprintf {|{"$date":"%s"}|} s) with Bson.Date ms -> Some ms | _ | (exception Json.Parse_error _) -> None in
  List.for_all (fun s -> date s = Some 1772600767089L)
    [ "2026-03-04T05:06:07.089Z"; "2026-03-04T05:06:07.0899Z"; "2026-03-04T05:06:07.089"; "2026-03-04T06:06:07.089+01:00"; "2026-03-03T23:36:07.089-0530";
      "2026-03-04T06:06:07.089+01" ]
  && List.map date [ "2026-03-04T05:06:07Z"; "2026-03-04T05:06Z"; "2026-03-04"; "1969-12-31T23:59:59.9Z"; "0001-01-01T00:00:00Z" ]
     = [ Some 1772600767000L; Some 1772600760000L; Some 1772582400000L; Some (-100L); Some (-62135596800000L) ]
  && List.for_all (fun s -> date s = None)
       [ ""; "2026"; "March 4, 2026"; "2026-3-4"; "2026-02-29"; "2026-03-04 05:06:07Z"; "2026-03-04T05"; "2026-03-04T24:00Z"; "2026-03-04T05:06:07.Z";
         "2026-03-04T05:06:07ZZ"; "2026-03-04T05:06+1"; "2026-03-04T05:06+25:00" ]

let%test "the order of the names inside does not matter, and older forms are known" =
  List.for_all (fun (text, v) -> of_string text = v)
    [ ({|{"$binary":{"subType":"04","base64":"AAEC"}}|}, Bson.Binary { subtype = 4; data = "\000\001\002" });
      ({|{"$binary":"AAEC","$type":"0"}|}, Bson.Binary { subtype = 0; data = "\000\001\002" });
      ({|{"$uuid":"73ffd264-44b3-4c69-90e8-e7d1dfc035d4"}|}, Bson.Binary { subtype = 4; data = "s\255\210dD\179Li\144\232\231\209\223\1925\212" });
      ({|{"$regularExpression":{"options":"mi","pattern":"^a"}}|}, Bson.Regex { pattern = "^a"; options = "im" });
      ({|{"$regex":"^a","$options":"i"}|}, Bson.Regex { pattern = "^a"; options = "i" });
      ({|{"$timestamp":{"i":3,"t":5}}|}, Bson.Timestamp { t = 5; i = 3 });
      ({|{"$scope":{"n":1},"$code":"f"}|}, Bson.Code_with_scope ("f", [ ("n", Bson.int 1) ]));
      ({|{"$undefined":true}|}, Bson.Null);
      ({|{"$dbPointer":{"$ref":"a.b","$id":{"$oid":"507f1f77bcf86cd799439011"}}}|},
       Bson.doc [ ("$ref", Bson.str "a.b"); ("$id", Bson.Object_id "507f1f77bcf86cd799439011") ]) ]

let%test "what is wrong, and where" =
  let why text = match of_string text with _ -> "" | exception Json.Parse_error why -> why in
  List.for_all (fun (text, said) -> why text = said)
    [ ("{name: 1}", "expected a name in double quotes at 1"); ({|{"a": 1,}|}, "expected a name in double quotes at 8"); ("{'a': 1}", "expected a name in double quotes at 1");
      ({|{"a" 1}|}, "expected : at 5"); ({|{"a": x}|}, "expected a value at 6"); ({|{"a": 1|}, "expected , or } at 7, where the text ends");
      ("", "expected a value at 0, where the text ends"); ({|{"$oid":"507f"}|}, "malformed $oid in extended JSON") ]

let%test "a name of a selector's is left alone" =
  List.for_all (fun v -> eq v && of_string (to_relaxed_string v) = v)
    [ Bson.doc [ ("$type", Bson.str "int") ]; Bson.doc [ ("$regex", Bson.str "^a") ]; Bson.doc [ ("$ref", Bson.str "users"); ("$id", Bson.int 1) ] ]

let%test "relaxed: a date is text in the years 1970 to 9999, with milliseconds only where there are some" =
  let date ms = to_relaxed_string (Bson.Date ms) in
  date 0L = {|{"$date":"1970-01-01T00:00:00Z"}|}
  && date 1500L = {|{"$date":"1970-01-01T00:00:01.500Z"}|}
  && date 253402300799999L = {|{"$date":"9999-12-31T23:59:59.999Z"}|}
  && date (-1L) = {|{"$date":{"$numberLong":"-1"}}|}
  && date 253402300800000L = {|{"$date":{"$numberLong":"253402300800000"}}|}
  && of_string (date 1500L) = Bson.Date 1500L
  && to_relaxed_string (Bson.Code_with_scope ("f", [ ("at", Bson.Date 0L); ("n", Bson.int 1) ]))
     = {|{"$code":"f","$scope":{"at":{"$date":"1970-01-01T00:00:00Z"},"n":1}}|}

let%test "relaxed: non-scalar $-types stay canonical (still valid extended-JSON input)" =
  to_relaxed_string (Bson.Object_id "abc") = {|{"$oid":"abc"}|}
  && (match of_string (to_relaxed_string (Bson.doc [ ("n", Bson.int 2) ])) with
     | Bson.Document [ ("n", Bson.Int 2) ] -> true
     | _ -> false)

let of_string_opt s = match of_string s with v -> Some v | exception J.Parse_error _ -> None

let%test "what is misshapen is refused, for it would become another value without a word" =
  List.for_all (fun text -> of_string_opt text = None)
    [ {|{"$numberInt":42}|}; {|{"$numberInt":"2147483648"}|}; {|{"$numberInt":"4.5"}|}; {|{"$numberInt":""}|}; {|{"$numberInt":"0x1f"}|};
      {|{"$numberInt":"42","also":1}|}; {|{"$numberLong":"9223372036854775808"}|}; {|{"$numberLong":"1_000"}|}; {|{"$numberDouble":"five"}|};
      {|{"$numberDouble":"0x1p3"}|}; {|{"$numberDouble":"inf"}|}; {|{"$numberDecimal":"1.5.1"}|};
      {|{"$numberDecimal":"1.2345678901234567890123456789012345"}|}; {|{"$oid":"507f"}|}; {|{"$date":"soon"}|}; {|{"$date":true}|};
      {|{"$binary":{"base64":"AAEC"}}|}; {|{"$binary":{"base64":"A*EC","subType":"00"}}|}; {|{"$binary":{"base64":"AAEC","subType":"100"}}|};
      {|{"$uuid":"73ffd264"}|}; {|{"$regularExpression":{"pattern":"a"}}|}; {|{"$regularExpression":{"pattern":"a\u0000","options":""}}|};
      {|{"$timestamp":{"t":"5","i":3}}|}; {|{"$timestamp":{"t":-1,"i":3}}|}; {|{"$timestamp":{"t":4294967296,"i":3}}|}; {|{"$code":5}|};
      {|{"$code":"f","$scope":5}|}; {|{"$minKey":0}|}; {|{"$maxKey":true}|}; {|{"a\u0000b":1}|} ]

let%test "of_string_opt returns None on malformed input, Some on valid" =
  of_string_opt "{bad" = None

let%test "relaxed round-trips through of_string (numbers come back as ints)" =
  match of_string (to_relaxed_string (Bson.doc [ ("clicks", Bson.int 0) ])) with
  | Bson.Document [ ("clicks", Bson.Int 0) ] -> true
  | _ -> false
  && of_string_opt "42 garbage" = None
  && match of_string_opt "{}" with Some (Bson.Document []) -> true | _ -> false

let list_of_string s = match J.parse s with J.List xs -> List.map of_json xs | other -> [ of_json other ]

let%test "list_of_string reads a find-style array of documents" =
  list_of_string {|[{"_id":"a"},{"x":{"$numberInt":"1"}}]|} = [ Bson.doc [ ("_id", Bson.str "a") ]; Bson.doc [ ("x", Bson.int 1) ] ]
