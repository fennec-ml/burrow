(* The notation of mongosh. What it says is compared with extended JSON, which has tests of its own. *)

let same shell json = Bson.equal (Shell.doc shell) (Ejson.of_string json)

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
  Shell.doc "{ a: 5, b: 5.0, c: -5.5, d: .5, e: 1e3, f: 3000000000, g: -Infinity, h: Infinity }"
  = Bson.(doc [ ("a", int 5); ("b", int 5); ("c", float (-5.5)); ("d", float 0.5); ("e", int 1000); ("f", int 3_000_000_000); ("g", float neg_infinity); ("h", float infinity) ])

let%test "the words of JavaScript" = same "{ a: true, b: false, c: null, d: undefined }" {|{"a": true, "b": false, "c": null, "d": null}|}

let%test "texts, and what is escaped in them" =
  Shell.doc {|{ a: 'it\'s "so"', b: "it's\n", c: '\u00e9\x41\ud83e\udd8a', d: 'é // no comment', e: '\ud83e' }|}
  = Bson.(doc [ ("a", str {|it's "so"|}); ("b", str "it's\n"); ("c", str "éA🦊"); ("d", str "é // no comment"); ("e", str "\u{FFFD}") ])

let%test "a slash in a regular expression" =
  Shell.doc {|{ a: /a\/b[/]c/x }|} = Bson.(doc [ ("a", Regex { pattern = {|a\/b[/]c|}; options = "x" }) ])

let%test "comments, lines and a comma after the last one" =
  same "// all\n{\n  a: [ 1, 2, ], /* and */\n  b: 1, // one\n}\n" {|{"a": [1, 2], "b": 1}|}

let%test "a pipeline, or a single stage" =
  Shell.docs "[ { $match: { a: 1 } }, { $limit: 3 } ]" = Ejson.list_of_string {|[{"$match": {"a": 1}}, {"$limit": 3}]|}
  && Shell.docs "{ $limit: 3 }" = Ejson.list_of_string {|{"$limit": 3}|}

let%golden "what cannot be read, and where" =
  let why text = match Shell.doc text with _ -> "?!" | exception Json.Parse_error why -> why in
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
let%prop "extended JSON is read as Ejson reads it" = fun (numbers : int list) (texts : string list) ->
  let d = Bson.(doc [ ("numbers", array (List.map int numbers)); ("texts", array (List.map str (List.filter String.is_valid_utf_8 texts))) ]) in
  Bson.equal (Shell.doc (Ejson.to_string d)) d
