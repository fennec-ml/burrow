(* What can be said of an index, and what of it counts. What is refused, and with which number, is in ../conformance/indexes.txt. *)
open Burrow_core
open Query
open Hunt_unit

let up = Bson.int 1
let yes = Bson.Bool true
let name = ("name", Bson.str "n")
let on path = ("key", Bson.doc [ (path, up) ])
let index fields = Key.of_description (Bson.doc fields)
let same_text what expected got = check_eq what ~show:Fun.id ~expected ~got

let%test_unit "it is listed in one order, however it was said" =
  let listed fields = Message.value (Document (Key.description (index fields))) in
  same_text "what counts, and what means nothing" {|{ v: 2, key: { a: 1 }, name: "n", background: true, hidden: true, sparse: false, expireAfterSeconds: 5 }|}
    (listed
       [ ("expireAfterSeconds", Float 5.9); ("background", up); name; ("sparse", Bool false); ("hidden", yes); on "a"; ("bits", up); ("ns", Bson.str "x") ]);
  same_text "an older version" {|{ v: 1, key: { a: 1 }, name: "a_1" }|} (listed [ ("v", Float 1.); on "a"; ("unique", Bool false) ]);
  same_text "of a place" {|{ v: 2, key: { at: "2dsphere" }, name: "at_2dsphere", 2dsphereIndexVersion: 4 }|}
    (listed [ ("key", Bson.doc [ ("at", Bson.str "2dsphere") ]) ])

let%test_unit "a refusal has what was said" =
  let refused why fields = check_raises why (function Refused.Refused (_, said) -> said = why | _ -> false) (fun () -> index fields) in
  refused {|The field 'key' for an _id index must be {_id: 1}, but got { _id: -1 }|} [ ("key", Bson.doc [ ("_id", Bson.int (-1)) ]) ];
  refused {|The index name '_id_' is reserved for the _id index, which must have key pattern {_id: 1}, found key: { a: "hashed" }|}
    [ ("key", Bson.doc [ ("a", Bson.str "hashed") ]); ("name", Bson.str "_id_") ];
  refused "wildcardProjection paths must exclude all regular index fields, however 'b'is not excluded"
    [ ("key", Bson.doc [ ("$**", up); ("b", up) ]); ("wildcardProjection", Bson.doc [ ("a", Bson.int 0) ]) ]

let%test_unit "what makes it another one" =
  let answer ?filter ?(there = []) more =
    match Key.known ?filter (index (on "a" :: name :: more)) [ index (on "a" :: name :: there) ] with
    | true -> "there"
    | false -> "new"
    | exception Refused.Refused (code, _) -> string_of_int code
  in
  let is what expected got = same_text what expected got in
  is "itself" "there" (answer []);
  is "nothing that means nothing" "there" (answer [ ("v", up); ("background", yes); ("sparse", Bool false); ("unique", Bool false) ]);
  is "but what a mongod keeps of it" "85" (answer [ ("bucketSize", up) ]);
  is "whether it is seen" "85" (answer [ ("hidden", yes) ]);
  is "what it refuses" "86" (answer [ ("unique", yes) ]);
  let filter v = ("partialFilterExpression", Bson.doc [ ("a", v) ]) in
  let equal = Bson.doc [ ("$eq", up) ] in
  is "what it holds, by its words" "86" (answer [ filter up ] ~there:[ filter equal ]);
  let first _ (v : Bson.t) = match v with Document [ (_, Document [ ("$eq", v) ]) ] | Document [ (_, v) ] -> v | v -> v in
  is "or by what they say" "there" (answer [ filter up ] ~there:[ filter equal ] ~filter:(first ()));
  is "which can be another thing" "86" (answer [ filter (Bson.int 2) ] ~there:[ filter equal ] ~filter:(first ()))

let%test_unit "what it cannot have of a document is told" =
  let l = Bson.array and i = Bson.int in
  let below = Bson.doc [ ("e", l [ i 1 ]); ("f", l [ i 2 ]) ] and other = Bson.doc [ ("0", i 5) ] in
  let doc = Bson.doc [ ("_id", i 1); ("a", l [ i 1; i 2 ]); ("b", l [ i 3 ]); ("d", below); ("n", l [ i 4; other ]); ("t", Bson.str "x") ] in
  let refused why keys =
    let spec = index [ ("key", Bson.doc keys) ] in
    check_raises why (function Refused.Refused (_, said) -> said = why | _ -> false) (fun () -> Key.entries spec doc)
  in
  refused "cannot index parallel arrays [b] [a]" [ ("a", up); ("t", up); ("b", up); ("d.e", up) ];
  refused "cannot index parallel arrays [f] [e]" [ ("d.e", up); ("d.f", up) ];
  let hashed = "Error: hashed indexes do not currently support array values. Found array at path: " in
  refused (hashed ^ "d.e") [ ("t", up); ("d.e.x.y", Bson.str "hashed") ];
  refused (hashed ^ "a") [ ("a", up); ("t", Bson.str "hashed") ];
  refused
    "Ambiguous field name found in array (do not use numeric field names in embedded elements in an array), field: '0' for array: { 0: 4, 1: { 0: 5 } }"
    [ ("n.0", up) ];
  let all = {|{ _id: 1, a: [ 1, 2 ], b: [ 3 ], d: { e: [ 1 ], f: [ 2 ] }, n: [ 4, { 0: 5 } ], t: "x" }|} in
  refused (Printf.sprintf {|Can't extract geo keys: %s  geo element must be an array or object: t: "x"|} all) [ ("t", Bson.str "2dsphere") ];
  refused (Printf.sprintf "geo field only has 1 element :: caused by :: %s" all) [ ("b", Bson.str "2d") ]

let%test_unit "some mistakes are found when it is made, and not before" =
  let both = index [ ("key", Bson.doc [ ("a", Bson.str "hashed") ]); ("unique", yes) ] in
  check_raises "hashed and unique" (function Refused.Refused (16764, _) -> true | _ -> false) (fun () -> Key.check_build both);
  Key.check_build (index [ on "a"; ("unique", yes) ])
