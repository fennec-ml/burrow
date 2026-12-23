(* Numbers at the edge of what an integer holds, and those that are none, wherever a command counts something. *)
open Support

let values : Bson.t list =
  [ Int64 0x80000000L; Float 0x1p53; Int64 0x4000000000000000L; Int64 Int64.max_int; Float 0x1p63; Int64 Int64.min_int; Float 1e300; Float (-1e300); Float nan; Float infinity;
    Float neg_infinity; i (-1); Float 0.5; Float (-0.5); Float 2.5; i 0; Decimal128 "2.5"; Decimal128 "NaN"; Decimal128 "1E+6000" ]

(* of collection c with ten documents, for each of the values: what is seen of the answer, or the code of a refusal *)
let reading run : (string * (Bson.t -> Bson.t) * string) list =
  let many answer = i (List.length (batch answer)) in
  let pipeline ?(cursor = []) stages = run [ ("aggregate", s "c"); ("pipeline", l stages); ("cursor", d cursor) ] in
  let next more = let first = run [ ("find", s "c"); ("batchSize", i 2) ] in run ([ ("getMore", cursor first); ("collection", s "c") ] @ more) in
  [ ("limit", (fun v -> many (run [ ("find", s "c"); ("limit", v) ])), "10 10 10 10 10 e2 10 e2 10 10 e2 e2 10 10 2 10 2 10 10");
    ("skip", (fun v -> many (run [ ("find", s "c"); ("skip", v) ])), "0 0 0 0 0 e2 0 e2 10 0 e2 e2 10 10 8 10 8 10 0");
    ("skip and limit", (fun v -> many (run [ ("find", s "c"); ("skip", v); ("limit", v) ])), "0 0 0 0 0 e2 0 e2 10 0 e2 e2 10 10 2 10 2 10 0");
    ("sorted", (fun v -> many (run [ ("find", s "c"); ("sort", d [ ("a", i (-1)) ]); ("skip", v); ("limit", v) ])), "0 0 0 0 0 e2 0 e2 10 0 e2 e2 10 10 2 10 2 10 0");
    ("batchSize", (fun v -> many (run [ ("find", s "c"); ("batchSize", v) ])), "10 10 10 10 10 e2 10 e2 0 10 e2 e2 0 0 2 0 2 0 10");
    ("maxTimeMS", (fun v -> many (run [ ("find", s "c"); ("filter", d [ ("_id", i 1) ]); ("maxTimeMS", v) ])), "e2 e2 e2 e2 e9 e2 e9 e9 e9 e9 e9 e2 e9 e9 e9 1 e9 e9 e9");
    ("count, limit", (fun v -> get "n" (run [ ("count", s "c"); ("limit", v) ])), "10 10 10 10 e9 e2 e9 e9 e9 e9 e9 1 e9 e9 e9 10 e9 e9 e9");
    ("count, skip", (fun v -> get "n" (run [ ("count", s "c"); ("skip", v) ])), "0 0 0 0 0 e2 0 e2 10 0 e2 e2 10 10 8 10 8 10 0");
    ("$sample", (fun v -> many (pipeline [ d [ ("$sample", d [ ("size", v) ]) ] ])), "10 10 10 10 10 e28747 10 e28747 e28747 10 e28747 e28747 e28747 e28747 2 e28747 2 e28747 10");
    ("cursor.batchSize", (fun v -> many (pipeline ~cursor:[ ("batchSize", v) ] [])), "10 10 10 10 10 e2 10 e2 0 10 e2 e2 0 0 2 0 2 0 10");
    ("getMore, batchSize", (fun v -> many (next [ ("batchSize", v) ])), "8 8 8 8 8 e2 8 e2 8 8 e2 e2 8 8 2 8 2 8 8");
    ("getMore", (fun v -> many (run [ ("getMore", v); ("collection", s "c") ])), "e43 e14 e43 e43 e14 e43 e14 e14 e14 e14 e14 e14 e14 e14 e14 e14 e14 e14 e14");
    ("term", (fun v -> many (next [ ("term", v) ])), "8 e14 8 8 e14 8 e14 e14 e14 e14 e14 e14 e14 e14 e14 e14 e14 e14 e14");
    ("scale", (fun v -> get "scaleFactor" (run [ ("collStats", s "c"); ("scale", v) ])),
     "2147483647 2147483647 2147483647 2147483647 2147483647 e2 2147483647 e2 e2 2147483647 e2 e2 e2 e2 2 e2 2 e2 2147483647") ]

(* of collection x, which is made anew each time *)
let writing run : (string * (Bson.t -> Bson.t) * string) list =
  let create options = ignore (run [ ("drop", s "x") ]); ignore (run (("create", s "x") :: options)) in
  let option name = get ("0.options." ^ name) (l (batch (run [ ("listCollections", i 1); ("filter", d [ ("name", s "x") ]) ]))) in
  let index options = run [ ("createIndexes", s "x"); ("indexes", l [ d ([ ("key", d [ ("t", i 1) ]); ("name", s "t") ] @ options) ]) ] in
  let expiry () = get "1.expireAfterSeconds" (l (batch (run [ ("listIndexes", s "x") ]))) in
  let change options = ignore (run (("collMod", s "x") :: options)) in
  let by_id = [ ("clusteredIndex", d [ ("key", d [ ("_id", i 1) ]); ("unique", yes) ]) ] and capped = [ ("capped", yes); ("size", i 1000) ] in
  [ ("expireAfterSeconds", (fun v -> create []; ignore (index [ ("expireAfterSeconds", v) ]); expiry ()), "e67 e67 e67 e67 e67 e67 e67 e67 e67 e67 e67 e67 0 0 2 0 2 e67 e67");
    ("expireAfterSeconds, changed",
     (fun v -> create []; ignore (index [ ("expireAfterSeconds", i 9) ]); change [ ("index", d [ ("name", s "t"); ("expireAfterSeconds", v) ]) ]; expiry ()),
     "2147483647 2147483647 2147483647 2147483647 2147483647 e72 2147483647 e72 0 2147483647 e72 e72 0 0 2 0 2 0 2147483647");
    ("expireAfterSeconds by the _id", (fun v -> create (by_id @ [ ("expireAfterSeconds", v) ]); option "expireAfterSeconds"),
     "e72 e72 e72 e72 e72 e72 e72 e72 0 e72 e72 e72 0 0 2 0 2 0 e72");
    ("the same, changed", (fun v -> create (by_id @ [ ("expireAfterSeconds", i 9) ]); change [ ("expireAfterSeconds", v) ]; option "expireAfterSeconds"),
     "e72 e72 e72 e72 e72 e72 e72 e72 0 e72 e72 e72 0 0 2 0 2 0 e72");
    ("size", (fun v -> create [ ("capped", yes); ("size", v) ]; option "size"), "2147483648 e2 e2 e2 e2 e2 e2 e2 e2 e2 e2 e2 e2 e2 2 e2 2 e2 e2");
    ("max", (fun v -> create (capped @ [ ("max", v) ]); option "max"),
     "e2 e2 e2 e2 e2 2147483647 e2 2147483647 2147483647 e2 2147483647 2147483647 2147483647 2147483647 2 2147483647 2 2147483647 e2");
    ("cappedSize", (fun v -> create capped; change [ ("cappedSize", v) ]; option "size"), "2147483648 e2 e2 e2 e2 e2 e2 e2 e2 e2 e2 e2 e2 e2 2 e2 2 e2 e2");
    ("cappedMax", (fun v -> create capped; change [ ("cappedMax", v) ]; option "max"),
     "e2 e2 e2 e2 e2 2147483647 e2 2147483647 2147483647 e2 2147483647 2147483647 2147483647 2147483647 2 2147483647 2 2147483647 e2");
    ("wtimeout", (fun v -> get "n" (run [ ("insert", s "w"); ("documents", l [ d [] ]); ("writeConcern", d [ ("w", i 1); ("wtimeout", v) ]) ])), "e9 e9 e9 e9 e9 1 e9 1 1 e9 1 1 1 1 1 1 1 1 e9");
    ("the version of an index", (fun v -> create []; get "numIndexesAfter" (index [ ("v", v) ])), "e2 e2 e2 e2 e2 e2 e2 e2 e2 e2 e2 e67 e2 e2 e2 e67 e2 e2 e2") ]

let check_all topics =
  with_client @@ fun _ run ->
  ignore (run [ ("insert", s "c"); ("documents", l (List.init 10 (fun n -> d [ ("_id", i n); ("a", i n) ]))) ]);
  let seen f v = match f v with answer -> Option.fold ~none:"none" ~some:string_of_int (Query.Num.whole answer) | exception Query.Refused.Refused (code, _) -> "e" ^ string_of_int code in
  List.iter (fun (what, f, expected) -> check_eq what ~show:Fun.id ~expected ~got:(String.concat " " (List.map (seen f) values))) (topics run)

let%test_unit "where a command reads" = check_all reading
let%test_unit "where one writes" = check_all writing

let%test_unit "what says nothing of a time or a size is refused, not taken for none" =
  with_client @@ fun _ run ->
  ignore (run [ ("create", s "x"); ("clusteredIndex", d [ ("key", d [ ("_id", i 1) ]); ("unique", yes) ]); ("expireAfterSeconds", i 9) ]);
  List.iter (fun v -> refused 14 (fun () -> run [ ("collMod", s "x"); ("expireAfterSeconds", v) ])) [ yes; l [ i 1 ]; d [] ]

let () = exit (run ())
