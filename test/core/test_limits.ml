(* How deep, how long and how large something can be. The numbers are those that a mongod 8.3 gives. *)
open Burrow_core
open Query
open Hunt_unit

let refused what code f = check_raises what (function Refused.Refused (c, _) -> c = code | _ -> false) f
let one = Bson.int 1
let path n = String.concat "." (List.init n (fun _ -> "a"))

let%test_unit "any number becomes the nearest int" =
  let is v expected = check_eq (Bson.to_string v) ~expected ~got:(Num.whole v) in
  is (Int64 Int64.max_int) (Some max_int);
  is (Int64 Int64.min_int) (Some min_int);
  is (Float 1e300) (Some max_int);
  is (Float (float_of_int max_int)) (Some max_int);
  is (Float neg_infinity) (Some min_int);
  is (Float nan) (Some 0);
  is (Float (-2.9)) (Some (-2));
  is (Decimal128 "1E+6000") (Some max_int);
  is (Decimal128 "NaN") (Some 0);
  is (String "1") None;
  let near v expected = check_eq (Bson.to_string v) ~expected:(Some expected) ~got:(Num.nearest_int32 v) in
  near (Float 2.9) 2;
  near (Float (-1e300)) (-2147483648);
  near (Int64 9000000000L) 2147483647;
  near (Decimal128 "2.9") 3;
  near (Decimal128 "2.5") 2;
  near (Decimal128 "1E+300") 2147483647;
  near (Float nan) 0;
  check_eq "a sum" ~expected:7 ~got:(Num.sum 3 4);
  check_eq "one that is too large" ~expected:max_int ~got:(Num.sum max_int 1)

(* a document of so many levels, itself included *)
let levels n = List.fold_left (fun d _ -> Bson.doc [ ("a", d) ]) (Bson.doc [ ("x", one) ]) (List.init (n - 1) Fun.id)

(* what takes so many of something, and what it says to one more *)
let up_to most code what f =
  ignore (f most);
  refused (Printf.sprintf "%s: %d" what (most + 1)) code (fun () -> f (most + 1))

let%test_unit "the names of a path" =
  up_to 180 5729100 "selector" (fun n -> Matcher.compile (Bson.doc [ (path n, one) ]));
  up_to 200 15 "sort" (fun n -> Sorter.compile (Bson.doc [ (path n, one) ]));
  up_to 200 15 "projection" (fun n -> Projection.compile (Bson.doc [ (path n, one) ]));
  up_to 100 15 "projection below another" (fun n -> Projection.compile (Bson.doc [ (path 100, Bson.doc [ (path n, one) ]) ]));
  up_to 199 15 "expression" (fun n -> Expr.compile (Bson.str ("$" ^ path n)));
  up_to 199 15 "of a variable" (fun n -> Expr.compile (Bson.str ("$$ROOT." ^ path n)));
  up_to 255 10396001 "update" (fun n -> Modifier.compile (Bson.doc [ ("$set", Bson.doc [ (path n, one) ]) ]));
  up_to 255 10396001 "a sort in an update" (fun n ->
      Modifier.compile (Bson.doc [ ("$push", Bson.doc [ ("l", Bson.doc [ ("$each", Bson.array []); ("$sort", Bson.doc [ (path n, one) ]) ]) ]) ]));
  up_to 255 10396001 "index" (fun n -> Key.spec ~name:"i" (Bson.doc [ (path n, one) ]))

let%test_unit "the levels of what is asked" =
  let around n v = List.fold_left (fun v _ -> Bson.doc [ ("$nor", Bson.array [ v ]) ]) v (List.init n Fun.id) in
  up_to 99 15 "selector" (fun n -> Matcher.compile (around n (levels 1)));
  up_to 200 15 "projection" (fun n -> Projection.compile (levels n));
  up_to 197 15 "pipeline" (fun n -> Aggregate.compile [ Bson.doc [ ("$match", Bson.doc [ ("a", levels n) ]) ] ])

let%test_unit "the pipelines of a pipeline" =
  let within n = List.fold_left (fun l _ -> [ Bson.doc [ ("$unionWith", Bson.doc [ ("coll", Bson.str "c"); ("pipeline", Bson.array l) ]) ] ]) [] (List.init n Fun.id) in
  up_to 20 232 "one in the other" (fun n -> Aggregate.compile (within n));
  let stages n = List.init n (fun _ -> Bson.doc [ ("$set", Bson.doc [ ("a", one) ]) ]) in
  up_to 1000 7749501 "stages" (fun n -> Aggregate.compile (stages n));
  up_to 1000 7749501 "stages of a $facet" (fun n -> Aggregate.compile [ Bson.doc [ ("$facet", Bson.doc [ ("f", Bson.array (stages n)) ]) ] ]);
  up_to 1000 7749501 "of an update" (fun n -> Modifier.compile (Bson.array (stages n)))

let%test_unit "the levels and the bytes of a document" =
  let said what (code, why) f = check_raises what (( = ) (Refused.Refused (code, why))) f in
  let c = Minimongo.create () in
  ignore (Minimongo.insert c (levels 180));
  said "inserted" (15, "cannot insert document because it exceeds 180 levels of nesting") (fun () -> Minimongo.insert c (levels 181));
  let update ?upsert selector change = ignore (Minimongo.modify c ?upsert (Backend.query ~selector ~limit:1 ()) change) in
  ignore (Minimongo.insert c (Bson.doc [ ("_id", one) ]));
  let me = Bson.doc [ ("_id", one) ] and set path v = Bson.doc [ ("$set", Bson.doc [ (path, v) ]) ] in
  update me (set (path 180) one);
  said "updated" (15, "Document exceeds maximum nesting depth of 180") (fun () -> update me (set ("b." ^ path 180) one));
  let text n = Bson.str (String.make n 'x') and most = 16 * 1024 * 1024 in
  (* "t", its type, its length, the zero behind it, the _id, and what is around them *)
  let others = 1 + 2 + 4 + 1 + 9 + 5 in
  update me (Bson.doc [ ("t", text (most - others)) ]);
  said "updated to one byte more" (10334, "Resulting document after update is larger than 16777216") (fun () -> update me (Bson.doc [ ("t", text (most - others + 1)) ]));
  said "inserted with one byte more"
    (10334, "object to insert too large. size in bytes: 16777217, max size: 16777216")
    (fun () -> Minimongo.insert c (Bson.doc [ ("_id", Bson.int 2); ("t", text (most - others + 1)) ]));
  said "not there yet" (10334, "Document to upsert is larger than 16777216") (fun () ->
      update ~upsert:true (Bson.doc [ ("_id", Bson.int 3) ]) (set "t" (text most)));
  check_eq "nothing of these is there" ~show:string_of_int ~expected:2 ~got:(Minimongo.count (Minimongo.find c ()))

let%test_unit "the levels and the bytes of what is computed" =
  ignore (Limits.encode_made (levels 200));
  refused "201 levels" 15 (fun () -> Limits.encode_made (levels 201));
  let of_size n = Bson.doc [ ("t", Bson.str (String.make (n - 13) 'x')) ] in
  check_eq "16 KB more than a document that is kept" ~show:string_of_int ~expected:16793600 ~got:(String.length (Limits.encode_made (of_size 16793600)));
  refused "one byte more" 10334 (fun () -> Limits.encode_made (of_size 16793601))

let%test_unit "the characters to trim" =
  let trim n = Expr.run (Expr.compile (Bson.doc [ ("$trim", Bson.doc [ ("input", Bson.str "x"); ("chars", Bson.str (String.make n 'a')) ]) ])) Null in
  up_to 4096 12066800 "$trim" trim

let%test_unit "the indexes of a collection" =
  let with_indexes n =
    let c = Minimongo.create () in
    for k = 1 to n do Minimongo.ensure_index c ~name:(string_of_int k) ~keys:(Bson.doc [ (Printf.sprintf "f%d" k, one) ]) ~unique:false ~sparse:false done
  in
  up_to 63 67 "indexes beside that of the _id" with_indexes
