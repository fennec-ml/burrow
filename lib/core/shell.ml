(* It reads the notation into the extended JSON that means the same, [ObjectId('…')] into [{"$oid": "…"}], and {!Ejson} makes the values
   and refuses the wrong ones. *)

type reader = { text : string; mutable at : int; mutable depth : int }

let refuse r why =
  let before = String.sub r.text 0 (min r.at (String.length r.text)) in
  let line = List.length (String.split_on_char '\n' before) in
  let column = String.length before - (match String.rindex_opt before '\n' with Some i -> i | None -> -1) in
  raise (Json.Parse_error (Printf.sprintf "%s, at line %d, column %d" why line column))

let ends r = r.at >= String.length r.text
let fail r expected = refuse r (Printf.sprintf "%s, not %s" expected (if ends r then "the end" else Printf.sprintf "%C" r.text.[r.at]))
let peek r = if ends r then '\000' else r.text.[r.at]
let next r = r.at <- r.at + 1
let starts r s = String.length r.text - r.at >= String.length s && String.sub r.text r.at (String.length s) = s

let rec space r =
  match peek r with
  | ' ' | '\t' | '\n' | '\r' -> next r; space r
  | '/' when starts r "//" -> while not (ends r || peek r = '\n') do next r done; space r
  | '/' when starts r "/*" ->
    while not (ends r || starts r "*/") do next r done;
    if ends r then refuse r "a comment without an end";
    r.at <- r.at + 2;
    space r
  | _ -> ()

let taken r c = space r; peek r = c && (next r; true)
let expect r c = if not (taken r c) then fail r (Printf.sprintf "expected %c" c)

let while_ r holds =
  let from = r.at in
  while (not (ends r)) && holds (peek r) do next r done;
  String.sub r.text from (r.at - from)

let hex r digits =
  let s = String.sub r.text r.at (min digits (String.length r.text - r.at)) in
  match if String.length s = digits && not (String.contains s '_') then int_of_string_opt ("0x" ^ s) else None with
  | Some n -> r.at <- r.at + digits; n
  | None -> fail r (Printf.sprintf "expected %d hexadecimal digits" digits)

let quoted r =
  let quote = peek r and b = Buffer.create 16 in
  next r;
  let unicode () =
    let first = hex r 4 in
    let code =
      if first land 0xFC00 = 0xD800 && starts r "\\u" then begin
        r.at <- r.at + 2;
        0x10000 + ((first land 0x3FF) lsl 10) + (hex r 4 land 0x3FF)
      end
      else first
    in
    Buffer.add_utf_8_uchar b (if Uchar.is_valid code then Uchar.of_int code else Uchar.rep)
  in
  let rec go () =
    if ends r || peek r = '\n' then fail r (Printf.sprintf "expected the closing %c" quote);
    let c = peek r in
    next r;
    if c = '\\' then begin
      if ends r then fail r "expected what is escaped";
      let e = peek r in
      next r;
      (match e with
       | 'n' -> Buffer.add_char b '\n'
       | 't' -> Buffer.add_char b '\t'
       | 'r' -> Buffer.add_char b '\r'
       | 'b' -> Buffer.add_char b '\b'
       | 'f' -> Buffer.add_char b '\012'
       | 'x' -> Buffer.add_utf_8_uchar b (Uchar.of_int (hex r 2))
       | 'u' -> unicode ()
       | other -> Buffer.add_char b other);
      go ()
    end
    else if c <> quote then (Buffer.add_char b c; go ())
  in
  go ();
  Buffer.contents b

(* between slashes; one in brackets does not end it *)
let regex r =
  next r;
  let from = r.at in
  let rec go inside =
    match peek r with
    | '/' when not inside -> ()
    | '\\' -> next r; next r; go inside
    | c when ends r || c = '\n' -> fail r "expected the closing /"
    | '[' -> next r; go true
    | ']' -> next r; go false
    | _ -> next r; go inside
  in
  go false;
  let pattern = String.sub r.text from (r.at - from) in
  next r;
  Json.Obj [ ("$regularExpression", Obj [ ("pattern", String pattern); ("options", String (while_ r (function 'a' .. 'z' -> true | _ -> false))) ]) ]

let letter = function 'a' .. 'z' | 'A' .. 'Z' | '_' | '$' | '\128' .. '\255' -> true | _ -> false
let word r = while_ r (function '0' .. '9' -> true | c -> letter c)
let digits r = while_ r (function '0' .. '9' | 'a' .. 'z' | 'A' .. 'Z' | '.' | '+' | '-' -> true | _ -> false)

let number r =
  let from = r.at in
  let s = digits r in
  match if String.contains s '_' then None else float_of_string_opt s with
  | Some f when Float.is_finite f -> Json.Number f
  | _ when s = "-Infinity" -> Obj [ ("$numberDouble", String s) ]
  | _ -> r.at <- from; fail r "expected a number"

let rec value r : Json.t =
  space r;
  match peek r with
  | '{' -> deeper r (fun () -> Json.Obj (items r '}' (fun () -> let name = name r in expect r ':'; (name, value r))))
  | '[' -> deeper r (fun () -> Json.List (items r ']' (fun () -> value r)))
  | '"' | '\'' -> String (quoted r)
  | '/' -> regex r
  | '0' .. '9' | '-' | '.' -> number r
  | c when letter c -> let from = r.at in called r from (word r)
  | _ -> fail r "expected a value"

and deeper r f =
  if r.depth > 180 then refuse r "nested too deeply";
  next r;
  r.depth <- r.depth + 1;
  let v = f () in
  r.depth <- r.depth - 1;
  v

(* with commas between them, and one after the last if you like *)
and items : 'a. reader -> char -> (unit -> 'a) -> 'a list =
 fun r close item ->
  let rec go found =
    if taken r close then List.rev found
    else
      let found = item () :: found in
      if taken r ',' then go found
      else if taken r close then List.rev found
      else fail r (Printf.sprintf "expected , or %c" close)
  in
  go []

and name r =
  space r;
  match peek r with
  | '"' | '\'' -> quoted r
  | '0' .. '9' -> while_ r (function '0' .. '9' -> true | _ -> false)
  | c when letter c -> word r
  | _ -> fail r "expected a name"

and called r from w : Json.t =
  let arguments () = if taken r '(' then items r ')' (fun () -> value r) else [] in
  let wrong () = r.at <- from; refuse r (w ^ " has other arguments") in
  let text = function Json.String s -> s | Number f -> Json.to_string (Number f) | _ -> wrong () in
  let one name = match arguments () with [ v ] -> Json.Obj [ (name, String (text v)) ] | _ -> wrong () in
  match w with
  | "true" -> Bool true
  | "false" -> Bool false
  | "null" | "undefined" -> Null
  | "NaN" | "Infinity" -> Obj [ ("$numberDouble", String w) ]
  | "new" -> space r; let from = r.at in called r from (word r)
  | "ObjectId" -> one "$oid"
  | "UUID" -> one "$uuid"
  | "NumberInt" | "Int32" -> one "$numberInt"
  | "NumberLong" | "Long" -> one "$numberLong"
  | "NumberDecimal" | "Decimal128" -> one "$numberDecimal"
  | "Double" -> one "$numberDouble"
  | "ISODate" | "Date" -> ( match arguments () with [ ((String _ | Number _) as at) ] -> Obj [ ("$date", at) ] | _ -> wrong ())
  | "Timestamp" -> (
    match arguments () with
    | [ (Number _ as t); (Number _ as i) ] -> Obj [ ("$timestamp", Obj [ ("t", t); ("i", i) ]) ]
    | [ Obj [ ("t", t); ("i", i) ] ] -> Obj [ ("$timestamp", Obj [ ("t", t); ("i", i) ]) ]
    | _ -> wrong ())
  | "BinData" -> (
    match arguments () with
    | [ Number kind; String data ] when Float.is_integer kind && kind >= 0. && kind < 256. ->
      Obj [ ("$binary", Obj [ ("base64", String data); ("subType", String (Printf.sprintf "%02x" (int_of_float kind))) ]) ]
    | _ -> wrong ())
  | "MinKey" -> ignore (arguments ()); Obj [ ("$minKey", Number 1.) ]
  | "MaxKey" -> ignore (arguments ()); Obj [ ("$maxKey", Number 1.) ]
  | _ -> r.at <- from; refuse r (w ^ " is no value, and a text has quotes")

let read text =
  let r = { text; at = 0; depth = 0 } in
  let v = value r in
  space r;
  if not (ends r) then fail r "expected nothing more";
  v

let doc text = match read text with Obj _ as d -> Ejson.of_json d | _ -> fail { text; at = 0; depth = 0 } "expected a document"

(* The notation of mongosh. What it says is compared with extended JSON, which has tests of its own. *)
let%fixture same shell json = Bson.equal (doc shell) (Ejson.of_string json)

let%test "a query of the manual" =
  same "{ status: 'A', $or: [ { qty: { $lt: 30 } }, { item: /^p/i } ] }"
    {|{"status": "A", "$or": [{"qty": {"$lt": 30}}, {"item": {"$regularExpression": {"pattern": "^p", "options": "i"}}}]}|}

let%test "names: bare, quoted, dotted, a number, in another script" =
  same {|{ a_1: 1, "b c": 2, 'size.h': 3, 4: 5, größe: 6, $x: 7 }|} {|{"a_1": 1, "b c": 2, "size.h": 3, "4": 5, "größe": 6, "$x": 7}|}

let%test "what is written as a call" =
  same
    "{ _id: ObjectId('507f1f77bcf86cd799439011'), at: ISODate('2026-12-01T10:00:00Z'), then: new Date(1700000000000), day: ISODate('2026-12-01'), \
     n: NumberLong('9007199254740993'), i: NumberInt(5), d: NumberDecimal('0.10'), u: UUID('00112233-4455-6677-8899-aabbccddeeff'), b: BinData(0, 'AAEC'), \
     t: Timestamp(5, 1), s: Timestamp({ t: 5, i: 1 }), lo: MinKey, hi: MaxKey() }"
    {|{"_id": {"$oid": "507f1f77bcf86cd799439011"}, "at": {"$date": "2026-12-01T10:00:00Z"}, "then": {"$date": 1700000000000},
       "day": {"$date": "2026-12-01T00:00:00Z"}, "n": {"$numberLong": "9007199254740993"}, "i": 5, "d": {"$numberDecimal": "0.10"},
       "u": {"$uuid": "00112233-4455-6677-8899-aabbccddeeff"}, "b": {"$binary": {"base64": "AAEC", "subType": "00"}},
       "t": {"$timestamp": {"t": 5, "i": 1}}, "s": {"$timestamp": {"t": 5, "i": 1}}, "lo": {"$minKey": 1}, "hi": {"$maxKey": 1}}|}

let%test "numbers" =
  doc "{ a: 5, b: 5.0, c: -5.5, d: .5, e: 1e3, f: 3000000000, g: -Infinity, h: Infinity }"
  = Bson.(doc [ ("a", int 5); ("b", int 5); ("c", float (-5.5)); ("d", float 0.5); ("e", int 1000); ("f", int 3_000_000_000); ("g", float neg_infinity); ("h", float infinity) ])

let%test "the words of JavaScript" = same "{ a: true, b: false, c: null, d: undefined }" {|{"a": true, "b": false, "c": null, "d": null}|}

let%test "texts, and what is escaped in them" =
  doc {|{ a: 'it\'s "so"', b: "it's\n", c: '\u00e9\x41\ud83e\udd8a', d: 'é // no comment', e: '\ud83e' }|}
  = Bson.(doc [ ("a", str {|it's "so"|}); ("b", str "it's\n"); ("c", str "éA🦊"); ("d", str "é // no comment"); ("e", str "\u{FFFD}") ])

let%test "a slash in a regular expression" =
  doc {|{ a: /a\/b[/]c/x }|} = Bson.(doc [ ("a", Regex { pattern = {|a\/b[/]c|}; options = "x" }) ])

let%test "comments, lines and a comma after the last one" =
  same "// all\n{\n  a: [ 1, 2, ], /* and */\n  b: 1, // one\n}\n" {|{"a": [1, 2], "b": 1}|}

let%golden "what cannot be read, and where" =
  let why text = match doc text with _ -> "?!" | exception Json.Parse_error why -> why in
  String.concat "\n"
    (List.map
       (fun text -> Printf.sprintf "%-30s %s" (String.escaped text) (why text))
       [ ""; "[ 1 ]"; "{ a: 1"; "{ a 1 }"; "{ a: 1 b: 2 }"; "{ a: }"; "{ a: 'x }"; "{ a: 1 } }"; "{\n  a: 1,\n  b: paid\n}"; "{ a: ObjectId('5') }"; "{ a: ObjectId() }";
         "{ a: Date() }"; "{ a: 1.2.3 }"; "{ a: 1_000 }"; "{ a: /x }"; "{ a: '\\u12' }"; "{ /* a: 1 }"; "{ a: BinData(300, '') }"; "{ a: "; String.make 200 '[' ])
  [@@is {|
                                   expected a value, not the end, at line 1, column 1
    [ 1 ]                          expected a document, not '[', at line 1, column 1
    { a: 1                         expected , or }, not the end, at line 1, column 7
    { a 1 }                        expected :, not '1', at line 1, column 5
    { a: 1 b: 2 }                  expected , or }, not 'b', at line 1, column 8
    { a: }                         expected a value, not '}', at line 1, column 6
    { a: 'x }                      expected the closing ', not the end, at line 1, column 10
    { a: 1 } }                     expected nothing more, not '}', at line 1, column 10
    {\n  a: 1,\n  b: paid\n}       paid is no value, and a text has quotes, at line 3, column 6
    { a: ObjectId('5') }           malformed $oid in extended JSON
    { a: ObjectId() }              ObjectId has other arguments, at line 1, column 6
    { a: Date() }                  Date has other arguments, at line 1, column 6
    { a: 1.2.3 }                   expected a number, not '1', at line 1, column 6
    { a: 1_000 }                   expected , or }, not '_', at line 1, column 7
    { a: /x }                      expected the closing /, not the end, at line 1, column 10
    { a: '\\u12' }                 expected 4 hexadecimal digits, not '1', at line 1, column 9
    { /* a: 1 }                    a comment without an end, at line 1, column 12
    { a: BinData(300, '') }        BinData has other arguments, at line 1, column 6
    { a:                           expected a value, not the end, at line 1, column 6
    [[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[[ nested too deeply, at line 1, column 182
    |}]

(* JSON is the shell's notation as well *)
let%prop "extended JSON is read as Ejson reads it [budget 200ms: documents by chance]" = fun (numbers : int list) (texts : string list) ->
  let d = Bson.(doc [ ("numbers", array (List.map int numbers)); ("texts", array (List.map str (List.filter String.is_valid_utf_8 texts))) ]) in
  Bson.equal (doc (Ejson.to_string d)) d

let docs text = match read text with List l -> List.map Ejson.of_json l | v -> [ Ejson.of_json v ]

let%test "a pipeline, or a single stage" =
  docs "[ { $match: { a: 1 } }, { $limit: 3 } ]" = Ejson.list_of_string {|[{"$match": {"a": 1}}, {"$limit": 3}]|}
  && docs "{ $limit: 3 }" = Ejson.list_of_string {|{"$limit": 3}|}

let pp fmt v = Format.pp_print_string fmt (Bson.to_string v)
