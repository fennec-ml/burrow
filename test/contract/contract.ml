(* What a collection does, wherever it is. The same checks run on every kind of database. *)

open Burrow_db

exception Boom

let query = Backend.query
let doc = Bson.doc
let str = Bson.str
let int = Bson.int
let equal what expected got = Hunt_unit.check_eq what ~expected ~got
let person name = doc [ ("name", str name) ]
let all c = find c (query ())
let names c = List.sort compare (List.filter_map (fun d -> Bson.get_string d "name") (all c))
let set fields = doc [ ("$set", doc fields) ]
let failing f = match transaction (fun () -> f (); raise Boom) with () -> () | exception Boom -> ()

let refused what code f =
  Hunt_unit.check_raises (Printf.sprintf "%s: %d" what code) (function Query.Refused.Refused (n, _) -> n = code | _ -> false) f

let crud c =
  let ada = insert c (doc [ ("name", str "ada"); ("age", int 36) ]) in
  equal "an id given is kept" "bob" (insert c (doc [ ("_id", str "bob"); ("name", str "bob"); ("age", int 20) ]));
  equal "count" 2 (count c (doc []));
  let get id = find_one c (query ~selector:(doc [ ("_id", str id) ]) ()) in
  equal "find by the id that insert returned" (Some "ada") (Option.bind (get ada) (fun d -> Bson.get_string d "name"));
  equal "nothing found" None (get "nobody");
  refused "several at once" 14 (fun () -> insert c (Bson.array [ person "x"; person "y" ]));
  refused "one that is no document" 14 (fun () -> insert_many c [ person "x"; str "y" ]);
  equal "update one" 1 (update c ~multi:false ~upsert:false (doc [ ("_id", str "bob") ]) (set [ ("age", int 21) ]));
  equal "updated" (Some 21) (Option.bind (get "bob") (fun d -> Bson.get_int d "age"));
  equal "upsert" 1 (update c ~multi:false ~upsert:true (person "cy") (set [ ("age", int 5) ]));
  equal "upserted from the selector" [ "ada"; "bob"; "cy" ] (names c);
  equal "sort, skip and limit" [ Some "bob" ]
    (List.map (fun d -> Bson.get_string d "name") (find c (query ~sort:(doc [ ("age", int 1) ]) ~skip:1 ~limit:1 ())));
  equal "distinct" 3 (List.length (distinct c "age" (doc [])));
  let total = doc [ ("$group", doc [ ("_id", Bson.Null); ("n", doc [ ("$sum", str "$age") ]) ]) ] in
  equal "aggregate" [ Some 62 ] (List.map (fun d -> Bson.get_int d "n") (aggregate c [ total ]));
  equal "remove" 3 (remove c (doc []));
  equal "all gone" 0 (count c (doc []))

let updates c =
  let id = doc [ ("_id", str "a") ] in
  ignore (insert c (doc [ ("_id", str "a"); ("marks", Bson.array (List.map int [ 40; 90; 95 ])) ]));
  equal "array filters" 1
    (update c ~multi:false ~upsert:false ~filters:[ doc [ ("m", doc [ ("$gte", int 90) ]) ] ] id (doc [ ("$set", doc [ ("marks.$[m]", int 100) ]) ]));
  equal "the marks" [ Some [ Bson.int 40; Bson.int 100; Bson.int 100 ] ] (List.map (fun d -> Bson.get_list d "marks") (all c));
  equal "a pipeline" 1 (update c ~multi:false ~upsert:false id (Bson.array [ set [ ("best", doc [ ("$max", str "$marks") ]) ] ]));
  equal "the best" [ Some 100 ] (List.map (fun d -> Bson.get_int d "best") (all c));
  equal "one that matches and changes nothing" 1 (update c ~multi:false ~upsert:false id (set [ ("best", int 100) ]));
  equal "one that matches nothing" 0 (update c ~multi:true ~upsert:false (person "nobody") (set [ ("best", int 1) ]));
  refused "a whole document for many" 9 (fun () -> update c ~multi:true ~upsert:false (doc []) (person "everybody"));
  refused "the id stays" 66 (fun () -> update c ~multi:false ~upsert:false id (set [ ("_id", str "b") ]));
  refused "a string has no sum" 14 (fun () -> update c ~multi:false ~upsert:false id (doc [ ("$inc", doc [ ("marks", int 1) ]) ]));
  refused "an id twice" 11000 (fun () -> insert c id);
  refused "two ids" 2 (fun () -> insert c (doc [ ("_id", str "x"); ("a", int 1); ("_id", str "y") ]));
  let odd = doc [ ("a", Bson.array [ doc [ ("b\000c", int 1) ] ]) ] in
  refused "a name with a zero byte" 9867600 (fun () -> insert c odd);
  refused "in a document that takes the place of another" 9867600 (fun () -> update c ~multi:false ~upsert:false id odd);
  refused "a mistake in the query" 2 (fun () -> find c (query ~selector:(doc [ ("a", doc [ ("$no", int 1) ]) ]) ()))

let id v = doc [ ("_id", str v) ]
let ids c = List.sort compare (List.filter_map (fun d -> Bson.get_string d "_id") (all c))
let is_string = function Some (Bson.String _) -> true | _ -> false

let many c =
  equal "their ids" [ "a"; "b" ] (insert_many c [ id "a"; id "b" ]);
  equal "none" [] (insert_many c []);
  let made = insert_many c [ doc [ ("n", int 1) ]; doc [ ("n", int 2) ] ] in
  equal "found by the ids that were made" [ Some 1; Some 2 ]
    (List.map (fun i -> Option.bind (find_one c (query ~selector:(id i) ())) (fun d -> Bson.get_int d "n")) made);
  ignore (remove c (doc [ ("n", doc [ ("$gt", int 0) ]) ]));
  refused "one that is there" 11000 (fun () -> insert_many c [ id "c"; id "a"; id "d" ]);
  equal "those before it are there" [ "a"; "b"; "c" ] (ids c)

let one ?(multi = false) ?(upsert = false) ?(filters = []) selector change = Backend.Update { selector; change; multi; upsert; filters }

let several c =
  let n v = doc [ ("n", int v) ] and at n = Option.bind (find_one c (query ~selector:(id n) ())) (fun d -> Bson.get_int d "n") in
  let w =
    write c
      [ Insert (doc [ ("_id", str "a"); ("n", int 1) ]); Insert (doc [ ("_id", str "b"); ("n", int 2) ]); one (id "a") (set [ ("n", int 5) ]);
        one (id "b") (set [ ("n", int 2) ]); one ~upsert:true (id "c") (set [ ("n", int 7) ]); one ~multi:true (doc []) (doc [ ("$inc", n 1) ]);
        Replace { selector = id "b"; document = n 0; upsert = false }; Remove { selector = id "a"; multi = false };
        Remove { selector = n 99; multi = true } ]
  in
  equal "what came of them" (2, 6, 5, 1) (w.inserted, w.matched, w.modified, w.removed);
  equal "which one made a document" [ (4, Bson.str "c") ] w.upserted;
  equal "each saw what those before it did" [ None; Some 0; Some 8 ] (List.map at [ "a"; "b"; "c" ]);
  equal "none" 0 (write c []).matched;
  refused "the third is refused" 11000 (fun () -> write c [ one (id "b") (set [ ("n", int 1) ]); Insert (id "d"); Insert (id "b"); Insert (id "e") ]);
  equal "those before it are done" ([ "b"; "c"; "d" ], Some 1) (ids c, at "b");
  let w = write c ~ordered:false [ Insert (id "b"); Insert (id "f"); one (id "c") (doc [ ("$inc", doc [ ("_id", int 1) ]) ]); Remove { selector = id "d"; multi = false } ] in
  equal "all others are done" ((1, 1), [ "b"; "c"; "f" ]) ((w.inserted, w.removed), ids c);
  equal "and it says why" [ (0, Some 11000); (2, Some 14) ]
    (List.map (fun (i, e) -> (i, match e with Query.Refused.Refused (code, _) -> Some code | _ -> None)) w.refused);
  refused "a whole document is no change" 9 (fun () -> write c [ Insert (id "x"); one (id "b") (n 1) ]);
  refused "and operators are no document" 9 (fun () -> write c [ Insert (id "x"); Replace { selector = id "b"; document = set []; upsert = false } ]);
  equal "nothing was done then" [ "b"; "c"; "f" ] (ids c)

(* the id is a string, as that of an insert, unless something else is said *)
let upserts c =
  let marks l = Bson.array (List.map int l) in
  let made change selector =
    match change with
    | `Replace document -> (write c [ Replace { selector; document; upsert = true } ]).upserted
    | `Update change -> (write c [ one ~upsert:true selector change ]).upserted
  in
  let by_string what change selector =
    match made change selector with
    | [ (0, (Bson.String s as given)) ] -> equal what (Some given) (Option.bind (find_one c (query ~selector:(id s) ())) (fun d -> Bson.get d "_id"))
    | _ -> Hunt_unit.fail (what ^ ": the id is no string")
  in
  by_string "operators" (`Update (set [ ("x", int 1) ])) (person "a");
  by_string "$setOnInsert" (`Update (doc [ ("$setOnInsert", doc [ ("x", int 1) ]) ])) (person "b");
  by_string "a pipeline" (`Update (Bson.array [ set [ ("x", doc [ ("$add", Bson.array [ int 1; int 1 ]) ]) ] ])) (person "c");
  by_string "a document" (`Replace (person "d")) (person "d");
  equal "which is there as it was given" [ Some "$d" ]
    (ignore (made (`Replace (doc [ ("name", str "e"); ("x", str "$d") ])) (person "e")); List.map (fun d -> Bson.get_string d "x") (find c (query ~selector:(person "e") ())));
  equal "a second time it matches" [] (made (`Replace (doc [ ("name", str "d"); ("x", int 3) ])) (person "d"));
  equal "the selector says it" [ (0, int 7) ] (made (`Update (set [ ("x", int 1) ])) (doc [ ("_id", int 7) ]));
  equal "the change says it" [ (0, int 8) ] (made (`Update (doc [ ("$setOnInsert", doc [ ("_id", int 8) ]) ])) (person "f"));
  equal "the document says it" [ (0, int 9) ] (made (`Replace (doc [ ("_id", int 9) ])) (person "g"));
  ignore (update c ~multi:false ~upsert:true (person "h") (set [ ("x", int 1) ]));
  equal "by update" true (is_string (Option.bind (find_one c (query ~selector:(person "h") ())) (fun d -> Bson.get d "_id")));
  let after = find_and_update c ~upsert:true ~after:true (person "i") (set [ ("x", marks [ 1 ]) ]) in
  equal "by find_and_update" true (is_string (Option.bind after (fun d -> Bson.get d "_id")))

let one_found c =
  let job n state = doc [ ("_id", str (string_of_int n)); ("since", int n); ("state", str state) ] in
  ignore (insert_many c [ job 3 "waiting"; job 1 "taken"; job 2 "waiting"; job 4 "waiting" ]);
  let since order = doc [ ("since", int order) ] and waiting = doc [ ("state", str "waiting") ] and taken = set [ ("state", str "taken") ] in
  let told d = Option.map (fun d -> (Bson.get_string d "_id", Bson.get_string d "state")) d in
  equal "as it was" (Some (Some "2", Some "waiting")) (told (find_and_update c waiting taken ~sort:(since 1)));
  equal "as it is" (Some (Some "3", Some "taken")) (told (find_and_update c waiting taken ~sort:(since 1) ~after:true));
  equal "some fields" (Some [ "since" ])
    (Option.map (fun d -> List.map fst (Bson.fields d)) (find_and_update c waiting taken ~fields:(doc [ ("since", int 1); ("_id", int 0) ])));
  equal "nobody waits" None (find_and_update c waiting taken);
  equal "nothing was there before" None (find_and_update c waiting (set [ ("since", int 9) ]) ~upsert:true);
  equal "it is there now" 1 (count c waiting);
  equal "a mistake in the projection" None
    (match find_and_remove c waiting ~fields:(doc [ ("a", int 1); ("b", int 0) ]) with d -> d | exception Query.Refused.Refused _ -> None);
  equal "changed nothing" 1 (count c waiting);
  equal "the last one goes" (Some (Some "4", Some "taken")) (told (find_and_remove c (doc [ ("state", str "taken") ]) ~sort:(since (-1))));
  equal "and is gone" 0 (count c (id "4"));
  equal "no such one" None (find_and_remove c (id "4"));
  let marks = doc [ ("_id", str "m"); ("marks", Bson.array [ int 1; int 5; int 9 ]) ] in
  ignore (insert c marks);
  equal "array filters" (Some [ int 1; int 0; int 0 ])
    (Option.bind
       (find_and_update c (id "m") ~after:true ~filters:[ doc [ ("m", doc [ ("$gt", int 4) ]) ] ] (set [ ("marks.$[m]", int 0) ]))
       (fun d -> Bson.get_list d "marks"));
  let that_matched = doc [ ("marks.$", int 1) ] and seen = Option.map (fun d -> Bson.get_list d "marks") in
  equal "the one that matched" (Some (Some [ int 1 ])) (seen (find_one c (query ~selector:(doc [ ("marks", int 1) ]) ~fields:that_matched ())));
  let change ~after n = find_and_update c (doc [ ("marks", int n) ]) (set [ ("marks", Bson.array [ int 2 ]) ]) ~fields:that_matched ~after in
  refused "it is not known of what comes after" 2 (fun () -> change 1 ~after:true);
  equal "as it was before" (Some (Some [ int 1 ])) (seen (change 1 ~after:false))

(* where there are many names, they are looked for in another way *)
let wide c =
  let name k = "f" ^ string_of_int k in
  let fields ks value = doc (List.map (fun k -> (name k, value k)) ks) in
  let all = List.init 300 Fun.id in
  let even, odd = List.partition (fun k -> k mod 2 = 0) all in
  let names ks = Some ("_id" :: List.map name ks) and seen = Option.map (fun d -> List.map fst (Bson.fields d)) in
  let found fields = seen (find_one c (query ~selector:(id "w") ~fields ())) in
  let computed stages = seen (match aggregate c stages with [ d ] -> Some d | _ -> None) in
  ignore (insert c (doc (("_id", str "w") :: Bson.fields (fields all int))));
  equal "these fields" (names even) (found (fields even (fun _ -> int 1)));
  equal "all others" (names odd) (found (fields even (fun _ -> int 0)));
  equal "these, in a pipeline" (names even) (computed [ doc [ ("$project", fields even (fun _ -> int 1)) ] ]);
  equal "values of as many" (names even) (computed [ doc [ ("$project", fields even (fun k -> str ("$" ^ name (k + 1)))) ] ]);
  equal "a group by as many" [ Some (Bson.Document (List.map (fun k -> (name k, int k)) even)) ]
    (List.map (fun d -> Bson.get d "_id") (aggregate c [ doc [ ("$group", doc [ ("_id", fields even (fun k -> str ("$" ^ name k))) ]) ] ]));
  equal "changed" 1 (update c ~multi:false ~upsert:false (id "w") (doc [ ("$inc", fields even (fun _ -> int 1)); ("$unset", fields odd (fun _ -> int 1)) ]));
  equal "each of them" [ doc (("_id", str "w") :: List.map (fun k -> (name k, int (k + 1))) even) ] (find c (query ()))

let counting c =
  equal "nothing" 0 (estimated_count c);
  ignore (insert_many c (List.init 30 (fun i -> doc [ ("n", int i) ])));
  equal "all of them" 30 (estimated_count c)

let parts c =
  for i = 1 to 250 do ignore (insert c (doc [ ("_id", int i); ("even", Bson.bool (i mod 2 = 0)) ])) done;
  let ids ?size q = let got = ref [] in iter ?size c q (fun d -> got := Option.get (Bson.get_int d "_id") :: !got); List.rev !got in
  let sort = doc [ ("_id", int 1) ] in
  equal "all, in order" (List.init 250 succ) (ids ~size:7 (query ~sort ()));
  equal "as many as fit exactly" (List.init 250 succ) (ids ~size:125 (query ~sort ()));
  equal "a query" (List.init 5 (fun i -> 6 + (2 * i))) (ids ~size:2 (query ~selector:(doc [ ("even", Bson.bool true) ]) ~sort ~skip:2 ~limit:5 ()));
  refused "less than none" 2 (fun () -> query ~limit:(-1) ());
  refused "less than none to be left out" 2 (fun () -> query ~skip:(-1) ());
  equal "as many as there can be" [ 249; 250 ] (ids (query ~sort ~skip:248 ~limit:max_int ()));
  equal "and none behind them" [] (ids (query ~sort ~skip:max_int ~limit:max_int ()));
  equal "none" [] (ids (query ~selector:(person "x") ()));
  equal "and it can write meanwhile" 250
    (let n = ref 0 in
     iter ~size:10 c (query ~sort ()) (fun d -> incr n; ignore (update c ~multi:false ~upsert:false d (set [ ("seen", Bson.bool true) ])));
     !n);
  equal "all of it was seen" 250 (count c (doc [ ("seen", Bson.bool true) ]));
  let stopped = ref 0 in
  (try iter ~size:10 c (query ()) (fun _ -> incr stopped; if !stopped = 15 then raise Boom) with Boom -> ());
  equal "it can stop" 15 !stopped;
  let run ?size stages = let got = ref [] in iter_aggregate ?size c stages (fun d -> got := Bson.get_int d "n" :: !got); List.rev !got in
  let last = doc [ ("$match", doc [ ("_id", doc [ ("$gt", int 240) ]) ]) ] and in_order = doc [ ("$sort", sort) ] in
  let doubled = doc [ ("$project", doc [ ("n", doc [ ("$multiply", Bson.array [ str "$_id"; int 2 ]) ]) ]) ] in
  equal "a pipeline" (List.init 10 (fun i -> Some (482 + (2 * i)))) (run ~size:3 [ last; in_order; doubled ]);
  equal "one that needs all of them" [ Some 250 ] (run [ doc [ ("$group", doc [ ("_id", Bson.Null); ("n", doc [ ("$sum", int 1) ]) ]) ] ]);
  equal "and one that finds nothing" [] (run [ doc [ ("$match", person "x") ] ])

(* a result of more than the 16 MB that a server puts into one answer *)
let large c =
  let half = String.make 6_000_000 'x' in
  for _ = 1 to 4 do ignore (insert c (doc [ ("half", str half) ])) done;
  equal "all of it comes" 24_000_000 (List.fold_left (fun n d -> n + String.length (Option.get (Bson.get_string d "half"))) 0 (all c))

let limits c =
  let megabytes n = str (String.make (n * 1024 * 1024) 'x') in
  let rec levels n = if n = 1 then doc [ ("a", int 1) ] else doc [ ("a", levels (n - 1)) ] in
  let id = doc [ ("_id", str "a") ] in
  let change fields () = update c ~multi:false ~upsert:false id (set fields) in
  ignore (insert c (doc [ ("_id", str "a"); ("deep", levels 179); ("half", megabytes 8) ]));
  refused "181 levels" 15 (fun () -> insert c (levels 181));
  refused "181 levels after an update" 15 (change [ ("a", levels 180) ]);
  refused "17 MB" 10334 (fun () -> insert c (doc [ ("a", megabytes 17) ]));
  refused "more than 16 MB after an update" 10334 (change [ ("a", megabytes 8) ]);
  equal "nothing has changed" [ Some (levels 179) ] (List.map (fun d -> Bson.get d "deep") (all c))

let pipelines db =
  let orders = collection db "orders" and people = collection db "people" and totals = collection db "totals" in
  List.iter (fun n -> ignore (insert people (doc [ ("_id", str n); ("name", str (String.uppercase_ascii n)) ]))) [ "ada"; "bob" ];
  List.iter (fun (who, n) -> ignore (insert orders (doc [ ("who", str who); ("n", int n) ]))) [ ("ada", 1); ("bob", 2); ("ada", 5) ];
  let join = doc [ ("from", str "people"); ("localField", str "who"); ("foreignField", str "_id"); ("as", str "p") ] in
  let joined = aggregate orders [ doc [ ("$sort", doc [ ("n", int 1) ]) ]; doc [ ("$lookup", join) ]; doc [ ("$unwind", str "$p") ] ] in
  equal "joined" [ Some "ADA"; Some "BOB"; Some "ADA" ] (List.map (fun d -> Option.bind (Bson.get d "p") (fun p -> Bson.get_string p "name")) joined);
  let sum = doc [ ("$group", doc [ ("_id", str "$who"); ("n", doc [ ("$sum", str "$n") ]) ]) ] in
  let sums () = List.sort compare (List.map (fun d -> (Bson.get_string d "_id", Bson.get_int d "n")) (all totals)) in
  equal "written, not returned" [] (aggregate orders [ sum; doc [ ("$out", str "totals") ] ]);
  equal "$out" [ (Some "ada", Some 6); (Some "bob", Some 2) ] (sums ());
  ignore (insert orders (doc [ ("who", str "cy"); ("n", int 9) ]));
  ignore (aggregate orders [ sum; doc [ ("$match", doc [ ("_id", str "cy") ]) ]; doc [ ("$merge", str "totals") ] ]);
  equal "$merge" [ (Some "ada", Some 6); (Some "bob", Some 2); (Some "cy", Some 9) ] (sums ())

let indexes c =
  ensure_index c ~name:"email" ~keys:(doc [ ("email", int 1) ]) ~unique:true ~sparse:true;
  ensure_index c ~name:"email" ~keys:(doc [ ("email", int 1) ]) ~unique:true ~sparse:true;
  equal "declared once" 1 (List.length (List.filter (( = ) "email") (index_names c)));
  let ada = doc [ ("_id", str "ada"); ("email", str "a@b") ] in
  ignore (insert c ada);
  let taken index = function Query.Refused.Refused (11000, why) -> List.mem index (String.split_on_char ' ' why) | _ -> false in
  Hunt_unit.check_raises "a second one is refused" (taken "email") (fun () -> insert c (doc [ ("email", str "a@b") ]));
  Hunt_unit.check_raises "the same once more is refused for its id" (taken "_id_") (fun () -> insert c ada);
  ignore (insert c (doc []));
  ignore (insert c (doc []));
  equal "sparse: documents without it are not in the way" 3 (count c (doc []));
  equal "found through it" 1 (List.length (find c (query ~selector:(doc [ ("email", str "a@b") ]) ())));
  drop_index c ~name:"email";
  drop_index c ~name:"email";
  equal "dropped" false (List.mem "email" (index_names c));
  ensure_index c ~keys:(doc [ ("email", int 1); ("at", int (-1)) ]);
  equal "one that nobody named" true (List.mem "email_1_at_-1" (index_names c));
  drop_index c ~name:"email_1_at_-1";
  equal "an update is of one, and makes none" (1, 0)
    (update c (doc []) (doc [ ("$set", doc [ ("n", int 1) ]) ]), update c (doc [ ("_id", str "nobody") ]) (doc [ ("$set", doc [ ("n", int 1) ]) ]));
  equal "only one has it" (1, 3) (count c (doc [ ("n", int 1) ]), count c (doc []))

(* what is the same to people *)
let in_any_case = doc [ ("locale", str "en"); ("strength", int 2) ]
let in_order c ?collation ?(selector = doc []) by =
  List.filter_map (fun d -> Bson.get_string d "_id") (find c (query ~selector ~sort:(doc [ (by, int 1) ]) ?collation ()))

let collations c =
  ensure_index c ~name:"mail" ~keys:(doc [ ("mail", int 1) ]) ~unique:true ~sparse:false ~collation:in_any_case;
  let user name = doc [ ("_id", str name); ("mail", str (name ^ "@Example.org")); ("city", str (if name = "Bob" then "ROME" else "Rome")) ] in
  let mail v = doc [ ("mail", str (v ^ "@example.ORG")) ] and collation = in_any_case in
  ignore (insert_many c (List.map user [ "ada"; "Bob"; "\u{e9}mile"; "Zoe" ]));
  refused "an address that is taken, written in another way" 11000 (fun () -> insert c (doc [ ("_id", str "eve"); ("mail", str "ADA@EXAMPLE.ORG") ]));
  equal "found, however it is written" [ "ada" ] (in_order c ~collation ~selector:(mail "ADA") "mail");
  equal "but only by who asks for that" [] (in_order c ~selector:(mail "ADA") "mail");
  equal "in the order of the bytes" [ "Bob"; "Zoe"; "ada"; "\u{e9}mile" ] (in_order c "_id");
  equal "in the order of the language" [ "ada"; "Bob"; "\u{e9}mile"; "Zoe" ] (in_order c ~collation "_id");
  equal "through the index, too" [ "ada"; "Bob"; "\u{e9}mile"; "Zoe" ] (in_order c ~collation "mail");
  equal "count" 1 (count c ~collation (mail "zOE"));
  equal "distinct" 1 (List.length (distinct c ~collation "city" (doc [])));
  let by_city = doc [ ("$group", doc [ ("_id", str "$city"); ("n", doc [ ("$sum", int 1) ]) ]) ] in
  equal "a group" [ Some 4 ] (List.map (fun d -> Bson.get_int d "n") (aggregate c ~collation [ by_city ]));
  let parts = ref [] in
  iter_aggregate c ~collation [ by_city ] (fun d -> parts := Bson.get_int d "n" :: !parts);
  equal "a group in parts" [ Some 4 ] !parts;
  equal "update" 1 (update c ~collation ~multi:true ~upsert:false (mail "BOB") (set [ ("n", int 1) ]));
  equal "an upsert finds it" 1 (update c ~collation ~multi:false ~upsert:true (mail "BOB") (set [ ("n", int 2) ]));
  let n = Option.map (fun d -> Bson.get_int d "n") in
  equal "one is found and changed" (Some (Some 3)) (n (find_and_update c ~collation ~after:true (mail "bob") (set [ ("n", int 3) ])));
  equal "several writes" 1 (write c ~collation [ one (mail "bob") (set [ ("n", int 4) ]); Remove { selector = mail "ZOE"; multi = false } ]).removed;
  equal "one is found and removed" (Some (Some 4)) (n (find_and_remove c ~collation (mail "BOB")));
  equal "remove" 1 (remove c ~collation (mail "ADA"));
  equal "what is left" [ "\u{e9}mile" ] (ids c);
  refused "a language that nobody speaks" 2 (fun () -> find c (query ~collation:(doc [ ("locale", str "xx") ]) ()))

(* one that all has where nothing else is said *)
let own_collation c ~settle =
  ensure_collation c in_any_case;
  ensure_collation c in_any_case;
  refused "another one" 48 (fun () -> ensure_collation c (doc [ ("locale", str "fr") ]));
  ensure_index c ~name:"city" ~keys:(doc [ ("city", int 1) ]) ~unique:false ~sparse:false;
  let seen = Hashtbl.create 8 in
  let put d = Hashtbl.replace seen (Option.get (Bson.get_string d "_id")) () in
  let gone d = Hashtbl.remove seen (Option.get (Bson.get_string d "_id")) in
  let h = observe c (query ~selector:(doc [ ("city", str "rome") ]) ()) ~added:put ~changed:(fun now _ -> put now) ~removed:gone in
  let user name city = doc [ ("_id", str name); ("city", str city) ] in
  ignore (insert_many c [ user "ada" "Rome"; user "Bob" "ROME"; user "cy" "Paris" ]);
  refused "an id that is taken, written in another way" 11000 (fun () -> insert c (user "ADA" "Oslo"));
  equal "found by the id" [ "Bob" ] (in_order c ~selector:(id "BOB") "_id");
  equal "and through an index" [ "ada"; "Bob" ] (in_order c ~selector:(doc [ ("city", str "rOmE") ]) "_id");
  equal "but not in the order of the bytes" [ "cy" ] (in_order c ~collation:(doc [ ("locale", str "simple") ]) ~selector:(doc [ ("city", str "Paris") ]) "_id");
  let sees what expected =
    let now () = List.sort compare (List.of_seq (Hashtbl.to_seq_keys seen)) in
    settle (fun () -> now () = expected);
    equal what expected (now ())
  in
  sees "a live query" [ "Bob"; "ada" ];
  ignore (update c ~multi:false ~upsert:false (id "CY") (set [ ("city", str "ROME") ]));
  ignore (remove c (id "bob"));
  sees "what changes for it" [ "ada"; "cy" ];
  h.stop ()

let validator c =
  let title = doc [ ("bsonType", str "string"); ("minLength", int 3) ] in
  let schema = doc [ ("bsonType", str "object"); ("required", Bson.array [ str "title" ]); ("properties", doc [ ("title", title) ]) ] in
  ensure_validator c (Some (doc [ ("$jsonSchema", schema) ]));
  ignore (insert c (doc [ ("_id", str "a"); ("title", str "hello") ]));
  let refused what fields = refused what 121 (fun () -> insert c (doc fields)) in
  refused "wrong type" [ ("title", int 7) ];
  refused "too short" [ ("title", str "x") ];
  refused "missing" [];
  refused "missing, and the id is taken" [ ("_id", str "a") ];
  let says word why = List.exists (fun i -> String.sub why i (String.length word) = word) (List.init (String.length why - String.length word + 1) Fun.id) in
  let told words = function Query.Refused.Refused (121, why) -> List.for_all (fun word -> says word why) words | _ -> false in
  let short = doc [ ("title", str "x") ] in
  Hunt_unit.check_raises "it says why" (told [ "title"; "minLength"; "specified string length was not satisfied" ]) (fun () -> insert c short);
  Hunt_unit.check_raises "also of a change" (told [ "\"a\""; "title"; "minLength" ]) (fun () -> update c ~multi:false ~upsert:false (id "a") (set (Bson.fields short)));
  equal "only the valid one is there" 1 (count c (doc []))

let more_indexes c =
  let paid = doc [ ("paid", Bson.bool true) ] and keys = doc [ ("no", int 1) ] in
  ensure_index c ~name:"no" ~keys ~unique:true ~sparse:false ~partial:paid;
  let add no is = insert c (doc [ ("no", int no); ("paid", Bson.bool is) ]) in
  ignore (add 1 false); ignore (add 1 false); ignore (add 1 true);
  refused "only among those it is about" 11000 (fun () -> add 1 true);
  equal "the others are found all the same" 3 (count c (doc [ ("no", int 1) ]));
  ensure_index c ~name:"at" ~keys:(doc [ ("at", int 1) ]) ~unique:false ~sparse:false ~expire_after:3600.;
  equal "one that lets documents expire, and all in the order in which they were made" [ "no"; "at" ] (List.filter (( <> ) "_id_") (index_names c));
  refused "the same name for another index" 86 (fun () -> ensure_index c ~name:"at" ~keys ~unique:false ~sparse:false)

(* What many calculations read of each document, side by side: that is only faster, and a MongoDB server does without. *)
let columns c =
  let make () =
    ensure_index c ~name:"beside" ~keys:(doc [ ("$**", str "columnstore") ]) ~options:[ ("wildcardProjection", doc [ ("kind", int 1); ("of.n", int 1) ]) ] ~unique:false ~sparse:false
  in
  make ();
  make ();
  let house n = doc [ ("_id", int n); ("kind", str (if n mod 3 = 0 then "cafe" else "shop")); ("of", doc [ ("n", int n) ]); ("words", str (String.make 300 'w')) ] in
  ignore (insert_many c (List.init 3000 house));
  let few op n = doc [ ("of.n", doc [ (op, int n) ]) ] in
  let sums selector =
    let group = doc [ ("_id", str "$kind"); ("many", doc [ ("$sum", int 1) ]); ("sum", doc [ ("$sum", str "$of.n") ]) ] in
    let one d = (Bson.get_string d "_id", Bson.get_int d "many", Bson.get_int d "sum") in
    List.sort compare (List.map one (aggregate c [ doc [ ("$match", selector) ]; doc [ ("$group", group) ] ]))
  in
  let sees what ~all ~few:(cafes, many, sum) =
    equal (what ^ ": all") all (sums (doc []));
    equal (what ^ ": some") [ (Some "cafe", Some cafes, Some sum) ] (sums (doc [ ("kind", str "cafe"); ("of.n", doc [ ("$lt", int 10) ]) ]));
    equal (what ^ ": so many") many (count c (few "$lt" 10));
    equal (what ^ ": the kinds") 2 (List.length (distinct c "kind" (doc [])))
  in
  let changed () =
    equal "changed" 1 (update c ~multi:false ~upsert:false (few "$eq" 5) (set [ ("kind", str "cafe") ]));
    equal "and removed" 1 (remove c (few "$eq" 0));
    ignore (insert c (house 3000));
    sees "after that" ~all:[ (Some "cafe", Some 1001, Some 1501505); (Some "shop", Some 1999, Some 2999995) ] ~few:(4, 9, 23)
  in
  let as_before = sees ~all:[ (Some "cafe", Some 1000, Some 1498500); (Some "shop", Some 2000, Some 3000000) ] ~few:(4, 10, 18) in
  as_before "what was inserted";
  failing changed;
  as_before "undone";
  changed ();
  drop_index c ~name:"beside";
  equal "gone" false (List.mem "beside" (index_names c));
  sees "without it" ~all:[ (Some "cafe", Some 1001, Some 1501505); (Some "shop", Some 1999, Some 2999995) ] ~few:(4, 9, 23)

(* along a street that goes to the east, a hundredth of a degree from one to the next *)
let at lng lat = doc [ ("type", str "Point"); ("coordinates", Bson.array [ Float lng; Float lat ]) ]

let places c =
  ensure_index c ~name:"at" ~keys:(doc [ ("at", str "2dsphere") ]) ~unique:false ~sparse:false;
  ensure_index c ~name:"kind" ~keys:(doc [ ("kind", int 1); ("at", str "2dsphere") ]) ~unique:false ~sparse:false;
  let house n = doc [ ("_id", str (Printf.sprintf "%02d" n)); ("kind", str (if n mod 3 = 0 then "cafe" else "shop")); ("at", at (7. +. (0.01 *. float_of_int n)) 50.) ] in
  ignore (insert_many c (List.init 40 house));
  let field name q = doc [ (name, doc q) ] and and_ a b = doc (Bson.fields a @ Bson.fields b) in
  let near ?most lng = field "at" [ ("$near", doc (("$geometry", at lng 50.) :: Option.to_list (Option.map (fun d -> ("$maxDistance", int d)) most))) ] in
  let found ?skip ?limit selector = List.filter_map (fun d -> Bson.get_string d "_id") (find c (query ~selector ?skip ?limit ())) in
  equal "the nearest come first" [ "10"; "11"; "09"; "12" ] (found (near 7.102) ~limit:4);
  equal "those behind them" [ "09"; "12" ] (found (near 7.102) ~skip:2 ~limit:2);
  equal "no farther than that" [ "10"; "11"; "09" ] (found (near 7.102 ~most:1000));
  equal "of one kind" [ "09"; "12"; "06" ] (found (and_ (doc [ ("kind", str "cafe") ]) (near 7.102)) ~limit:3);
  equal "in parts" (found (near 7.102)) (let got = ref [] in iter ~size:7 c (query ~selector:(near 7.102) ()) (fun d -> got := Option.get (Bson.get_string d "_id") :: !got); List.rev !got);
  let ring = Bson.array (List.map (fun (x, y) -> Bson.array [ Float x; Float y ]) [ (7.095, 49.9); (7.145, 49.9); (7.145, 50.1); (7.095, 50.1); (7.095, 49.9) ]) in
  let inside = field "at" [ ("$geoWithin", field "$geometry" [ ("type", str "Polygon"); ("coordinates", Bson.array [ ring ]) ]) ] in
  equal "in a polygon" [ "10"; "11"; "12"; "13"; "14" ] (List.sort compare (found inside));
  equal "how many" 5 (count c inside);
  let circle = field "at" [ ("$geoWithin", doc [ ("$centerSphere", Bson.array [ Bson.array [ Float 7.1; Float 50. ]; Float (1. /. 6378.1) ]) ]) ] in
  equal "in a circle" [ "09"; "10"; "11" ] (List.sort compare (found circle));
  let stage = doc [ ("$geoNear", doc [ ("near", at 7.102 50.); ("key", str "at"); ("distanceField", str "far"); ("query", doc [ ("kind", str "cafe") ]) ]) ] in
  let far = List.filter_map (fun d -> Option.map (fun far -> int_of_float far) (Bson.get_float d "far")) (aggregate c [ stage; doc [ ("$limit", int 2) ] ]) in
  equal "with the distance" [ 858; 1287 ] far;
  refused "what is no place" 16755 (fun () -> insert c (doc [ ("at", at 200. 50.) ]));
  equal "one that moves" 1 (update c ~multi:false ~upsert:false (id "39") (set [ ("at", at 7.102 50.) ]));
  equal "is nearer" [ "39"; "10" ] (found (near 7.102) ~limit:2)

(* the same documents are valid everywhere *)
let schemas c =
  let property what = doc what in
  let schema =
    doc
      [ ("bsonType", str "object"); ("additionalProperties", Bson.bool false);
        ("properties",
         doc
           [ ("_id", property []); ("n", property [ ("bsonType", Bson.array [ str "int"; str "null" ]); ("minimum", int 1); ("maximum", int 9) ]);
             ("kind", property [ ("enum", Bson.array [ str "a"; str "b" ]) ]); ("mail", property [ ("pattern", str "^.+@.+$") ]);
             ("tags",
              property
                [ ("bsonType", str "array"); ("maxItems", int 2); ("uniqueItems", Bson.bool true); ("items", doc [ ("bsonType", str "string") ]) ]);
             ("at", property [ ("bsonType", str "object"); ("required", Bson.array [ str "x" ]) ]) ]) ]
  in
  ensure_validator c (Some (doc [ ("$jsonSchema", schema) ]));
  let valid fields = match insert c (doc fields) with _ -> true | exception Query.Refused.Refused (121, _) -> false in
  let good what fields = equal what true (valid fields) and bad what fields = equal what false (valid fields) in
  let strings l = Bson.array (List.map str l) in
  good "empty" []; good "in range" [ ("n", int 9) ]; good "null" [ ("n", Null) ];
  bad "above" [ ("n", int 10) ]; bad "below" [ ("n", int 0) ]; bad "another type" [ ("n", Float 2.5) ];
  good "one of" [ ("kind", str "b") ]; bad "none of" [ ("kind", str "c") ];
  good "pattern" [ ("mail", str "a@b") ]; bad "no pattern" [ ("mail", str "a") ];
  good "list" [ ("tags", strings [ "x"; "y" ]) ]; bad "too many" [ ("tags", strings [ "x"; "y"; "z" ]) ];
  bad "twice" [ ("tags", strings [ "x"; "x" ]) ]; bad "of another type" [ ("tags", Bson.array [ int 1 ]) ];
  good "nested" [ ("at", doc [ ("x", int 1) ]) ]; bad "nested without" [ ("at", doc []) ]; bad "unknown" [ ("other", int 1) ];
  refused "an update too" 121 (fun () -> update c ~multi:false ~upsert:false (doc [ ("n", int 9) ]) (set [ ("n", int 11) ]));
  ensure_validator c None;
  good "without it" [ ("other", int 1) ]

let files db =
  let bytes n = String.init n (fun i -> Char.chr (((i * 131) + 7) land 255)) in
  let files = Files.bucket ~chunk_size:100 (collection db) in
  List.iter (fun n -> equal (Printf.sprintf "%d bytes" n) (Some (bytes n)) (Files.get files (Files.put files (bytes n)))) [ 0; 1; 99; 100; 101; 350; 4096 ];
  let left = ref 5 in
  let id = Files.write files ~filename:"parts" (fun () -> if !left = 0 then None else (decr left; Some (bytes 130))) in
  equal "in parts" (Some (String.concat "" (List.init 5 (fun _ -> bytes 130)))) (Files.get files id);
  let range from length id = let b = Buffer.create 16 in ignore (Files.read files ~from ~length id (Buffer.add_string b)); Buffer.contents b in
  let id = Files.put files ~filename:"parts" (bytes 350) in
  List.iter
    (fun (from, length) -> equal (Printf.sprintf "%d from %d" length from) (String.sub (bytes 350) from (max 0 (min length (350 - from)))) (range from length id))
    [ (0, 1); (99, 2); (100, 100); (250, 100); (349, 5); (350, 1); (20, 300) ];
  equal "the newest of a name" (Some (Bson.Object_id id)) (Option.bind (Files.named files "parts") (fun d -> Bson.get d "_id"));
  Files.remove files id;
  equal "removed" (None, false) (Files.get files id, Files.read files id ignore);
  equal "by an id that none has" (None, None, false) (Files.get files "x", Files.stat files "x", Files.read files "x" ignore);
  equal "with its pieces" 0 (count (collection db "fs.chunks") (doc [ ("files_id", Object_id id) ]))

let creating db =
  failing (fun () -> ignore (insert (collection db "made") (person "ada")));
  equal "a collection made in a transaction goes with it" 0 (count (collection db "made") (doc []));
  transaction (fun () -> ignore (insert (collection db "made") (person "ada")));
  equal "or stays" 1 (count (collection db "made") (doc []))

let indexes_in_transactions db =
  let c = collection db "indexed" and other = collection db "indexed.other" in
  let unique c = ensure_index c ~name:"name" ~keys:(doc [ ("name", int 1) ]) ~unique:true ~sparse:false in
  transaction (fun () ->
      (* it has read and written before *)
      ignore (insert other (person "x"));
      ignore (insert c (person "ada"));
      unique c;
      ignore (insert c (person "bob"));
      unique c);
  equal "both are there" [ "ada"; "bob" ] (names c);
  refused "one from before it" 11000 (fun () -> ignore (insert c (person "ada")));
  refused "one from after it" 11000 (fun () -> ignore (insert c (person "bob")));
  equal "it is asked" 1 (count c (person "bob"));
  refused "twice in one transaction" 11000 (fun () ->
      transaction (fun () -> unique other; ignore (insert other (person "eve")); ignore (insert other (person "eve"))));
  equal "nothing of it stays" [ "x" ] (names other);
  let rule = Some (doc [ ("name", doc [ ("$exists", Bson.bool true) ]) ]) in
  refused "a validator holds at once" 121 (fun () -> transaction (fun () -> ignore (count c (doc [])); ensure_validator c rule; ignore (insert c (doc []))));
  transaction (fun () -> ignore (count c (doc [])); ensure_validator c None; drop_index c ~name:"name"; ignore (insert c (person "bob")));
  equal "without the index" 2 (count c (person "bob"))

(* a server keeps what was made for a transaction that then failed *)
let undone db =
  let c = collection db "undone" in
  ignore (insert c (person "ada"));
  let index () = ensure_index c ~name:"name" ~keys:(doc [ ("name", int 1) ]) ~unique:true ~sparse:false in
  failing (fun () -> index (); ignore (insert c (person "bob")); ensure_validator c (Some (doc [ ("no", int 1) ])));
  equal "no index" false (List.mem "name" (index_names c));
  ignore (insert c (person "ada"));
  ignore (remove c (person "ada"));
  index ();
  failing (fun () -> drop_index c ~name:"name"; ignore (insert c (person "bob")); ignore (insert c (person "bob")));
  ignore (insert c (person "bob"));
  refused "the index is back" 11000 (fun () -> ignore (insert c (person "bob")));
  (* and has done as much as it could *)
  let many = collection db "undone_many" in
  ignore (insert_many many (List.init 6000 (fun n -> doc [ ("_id", int n); ("n", int (5000 - n)) ])));
  let mistake = doc [ ("$expr", doc [ ("$gt", Bson.array [ doc [ ("$divide", Bson.array [ int 1; str "$n" ]) ]; int (-2) ]) ]) ] in
  let whole what mistaken =
    let w = write many ~ordered:false [ Insert (person "ada"); mistaken; Insert (person "bob") ] in
    equal (what ^ ", refused at the 5001st") [ 1 ] (List.map fst w.refused);
    equal (what ^ ": as they were") 6000 (count many (doc [ ("n", doc [ ("$exists", Bson.bool true) ]); ("a", Bson.Null) ]));
    equal (what ^ ": and the others") 2 (remove many (doc [ ("n", Bson.Null) ]))
  in
  whole "a change" (Update { selector = mistake; change = set [ ("a", int 1) ]; multi = true; upsert = false; filters = [] });
  whole "a removal" (Remove { selector = mistake; multi = true })

(* a server gives the transaction up, whatever the function makes of it *)
let refused_inside c =
  ignore (insert c (id "a"));
  let within what code f =
    refused what code (fun () ->
        transaction (fun () ->
            ignore (insert c (id "b"));
            (try f () with Query.Refused.Refused _ -> ());
            ignore (insert c (id "c"))));
    equal "nothing of it is there" [ "a" ] (ids c)
  in
  within "a write that is refused is the end of it, even if that is caught" 11000 (fun () -> ignore (insert c (id "a")));
  within "one of several" 11000 (fun () -> ignore (write c ~ordered:false [ Insert (id "a"); Insert (id "d") ]));
  within "or a query" 2 (fun () -> ignore (count c (doc [ ("a", doc [ ("$no", int 1) ]) ])));
  let writes = [ doc [ ("$out", str "copy") ] ] in
  within "or a pipeline that writes" 263 (fun () -> ignore (aggregate c writes));
  within "also if its result is read bit by bit" 263 (fun () -> iter_aggregate c writes ignore);
  transaction (fun () ->
      ignore (insert_many c [ id "b"; id "c" ]);
      ignore (write c [ one (id "b") (set [ ("n", int 1) ]); Remove { selector = id "c"; multi = false } ]);
      equal "found inside" (Some 2) (Option.bind (find_and_update c (id "b") (doc [ ("$inc", doc [ ("n", int 1) ]) ]) ~after:true) (fun d -> Bson.get_int d "n"));
      equal "counted inside" 2 (estimated_count c);
      ignore (find_and_remove c (id "a")));
  equal "all of it is there" [ "b" ] (ids c)

let transactions c =
  transaction (fun () ->
      ignore (insert c (person "ada"));
      equal "it is open" true (in_transaction ());
      equal "it reads its own writes" 1 (count c (doc [])));
  equal "it is over" false (in_transaction ());
  equal "committed" [ "ada" ] (names c);
  failing (fun () ->
      ignore (insert c (person "bob"));
      ignore (update c ~multi:true ~upsert:false (person "ada") (set [ ("name", str "eve") ]));
      equal "changes show inside" [ "bob"; "eve" ] (names c);
      ignore (remove c (person "eve")));
  equal "all of it rolled back" [ "ada" ] (names c);
  failing (fun () -> transaction (fun () -> ignore (insert c (person "inner"))));
  equal "an inner one does not commit on its own" [ "ada" ] (names c);
  let ran = ref [] in
  let later name () = ran := name :: !ran in
  failing (fun () -> on_commit (later "never"));
  transaction (fun () ->
      on_commit (later "first");
      transaction (fun () -> on_commit (later "second"));
      on_commit (fun () -> failwith "one that fails");
      on_commit (fun () -> raise Out_of_memory);
      equal "nothing runs before the commit" [] !ran);
  equal "after the commit, in order" [ "first"; "second" ] (List.rev !ran);
  on_commit (later "third");
  equal "at once outside" "third" (List.hd !ran)

(* in a transaction what comes next is read when it is asked for, too *)
let reading_on_in_transactions c =
  let numbers = List.init 250 Fun.id in
  let all () = List.filter_map (fun d -> Bson.get_int d "n") (find c (query ~sort:(doc [ ("n", int 1) ]) ())) in
  ignore (insert_many c (List.map (fun n -> doc [ ("_id", int n); ("n", int n) ]) numbers));
  let add_a_thousand d = ignore (update c ~multi:false ~upsert:false (doc [ ("_id", Option.get (Bson.get d "_id")) ]) (doc [ ("$inc", doc [ ("n", int 1000) ]) ])) in
  transaction (fun () -> iter ~size:20 c (query ()) add_a_thousand);
  equal "each of them once" (List.map (( + ) 1000) numbers) (all ());
  failing (fun () -> iter_aggregate ~size:20 c [ doc [ ("$match", doc []) ] ] add_a_thousand);
  equal "and none if it fails" (List.map (( + ) 1000) numbers) (all ())

(* [settle until] waits for changes that come over a network *)
let live c ~settle =
  let seen = Hashtbl.create 8 in
  let watch q =
    observe_changes c q
      ~added:(fun id d -> Hashtbl.replace seen id d)
      ~changed:(fun id fields cleared ->
        Hashtbl.replace seen id (Query.Diff.merge_doc (Hashtbl.find seen id) ~updated:(Bson.fields fields) ~removed:cleared))
      ~removed:(Hashtbl.remove seen)
  in
  let adults () = List.sort compare (Hashtbl.fold (fun _ d acc -> Option.get (Bson.get_string d "name") :: acc) seen []) in
  let sees what expected =
    settle (fun () -> adults () = expected);
    equal what expected (adults ())
  in
  let add name age = ignore (insert c (doc [ ("_id", str name); ("name", str name); ("age", int age) ])) in
  let age name n = ignore (update c ~multi:false ~upsert:false (doc [ ("_id", str name) ]) (set [ ("age", int n) ])) in
  add "ada" 36;
  add "kid" 9;
  let h = watch (query ~selector:(doc [ ("age", doc [ ("$gte", int 18) ]) ]) ()) in
  equal "what is there comes first, before it returns" [ "ada" ] (adults ());
  add "bob" 40;
  sees "one that is added" [ "ada"; "bob" ];
  age "kid" 18;
  sees "one that comes in" [ "ada"; "bob"; "kid" ];
  age "ada" 3;
  sees "one that leaves" [ "bob"; "kid" ];
  ignore (remove c (doc [ ("_id", str "bob") ]));
  sees "one that is removed" [ "kid" ];
  failing (fun () -> add "ghost" 50);
  add "last" 60;
  sees "one that rolled back is not there" [ "kid"; "last" ];
  let told = ref false in
  age "last" 61;
  fence c (fun () -> told := Option.bind (Hashtbl.find_opt seen "last") (fun d -> Bson.get_int d "age") = Some 61);
  settle (fun () -> !told);
  equal "a fence opens when the change has come" true !told;
  age "last" 62;
  (try fence c (fun () -> failwith "this one fails") with Failure _ -> ());
  add "next" 63;
  sees "what comes after one that failed" [ "kid"; "last"; "next" ];
  h.stop ();
  add "after" 70;
  equal "nothing after stop" [ "kid"; "last"; "next" ] (adults ())

(* the list itself, in its order, as often as it is another one *)
let lists c ~settle =
  let told = ref [] in
  let names = List.map (fun d -> Option.get (Bson.get_string d "_id")) in
  let hear docs = told := names docs :: !told in
  let sees what expected =
    settle (fun () -> List.nth_opt !told 0 = Some expected);
    equal what (Some expected) (List.nth_opt !told 0)
  in
  let put name n = ignore (update c ~multi:false ~upsert:true (id name) (set [ ("n", int n); ("of", str "all") ])) in
  (* by what is not shown *)
  let first_three = query ~sort:(doc [ ("n", int 1) ]) ~limit:3 ~fields:(doc [ ("of", int 1) ]) () in
  let h = subscribe c first_three hear in
  equal "that there is nothing is told as well, before it returns" [ [] ] !told;
  transaction (fun () -> List.iter (fun (name, n) -> put name n) [ ("c", 3); ("a", 1); ("d", 4); ("b", 2) ]);
  sees "in their order" [ "a"; "b"; "c" ];
  put "a" 9;
  sees "one that goes elsewhere" [ "b"; "c"; "d" ];
  put "aa" 3;
  sees "one that is equal to another" (names (find c first_three));
  failing (fun () -> put "ghost" 0);
  let so_far = List.length !told and heard = ref false in
  put "z" 100;
  fence c (fun () -> heard := true);
  settle (fun () -> !heard);
  equal "nothing when it is the same" so_far (List.length !told);
  h.stop ();
  let h = subscribe c (query ~selector:(doc [ ("room", int 1) ]) ()) (fun docs -> hear docs; if docs = [] then ignore (insert c (doc [ ("_id", str "own"); ("room", int 1) ]))) in
  sees "what is written when it is told" [ "own" ];
  h.stop ();
  let so_far = List.length !told in
  ignore (remove c (id "own"));
  equal "nothing after stop" so_far (List.length !told)

let how_many c ~settle =
  let told = ref [] in
  let sees what expected =
    settle (fun () -> List.length !told >= List.length expected);
    equal what expected (List.rev !told);
    told := []
  in
  let age name n = ignore (update c ~multi:false ~upsert:true (id name) (set [ ("name", str name); ("age", int n) ])) in
  let grown_up = doc [ ("age", doc [ ("$gte", int 18) ]) ] in
  let h = observe_count c grown_up (fun n -> told := n :: !told) in
  equal "that there is none is told as well, before it returns" [ 0 ] !told;
  told := [];
  transaction (fun () -> age "ada" 36; age "bob" 40; age "kid" 9; age "cy" 20; ignore (remove c (id "cy")));
  sees "once for all that a transaction has changed" [ 2 ];
  age "kid" 10;
  age "ada" 37;
  failing (fun () -> age "ghost" 50);
  age "kid" 18;
  sees "nothing as long as there are as many" [ 3 ];
  age "bob" 4;
  sees "one that leaves" [ 2 ];
  let anybody = observe_count ~collation:in_any_case c (person "ADA") (fun n -> told := n :: !told) in
  sees "by another collation" [ 1 ];
  h.stop ();
  ignore (remove c (doc []));
  sees "one that is stopped hears nothing more" [ 0 ];
  anybody.stop ()

let each_change c ~settle =
  let told = ref [] in
  let name what d = (what, Option.value ~default:"" (Bson.get_string d "_id")) in
  let hear : Backend.change -> unit = function
    | Inserted d -> told := name "inserted" d :: !told
    | Updated d -> told := name "updated" d :: !told
    | Removed (String v) -> told := ("removed", v) :: !told
    | Removed _ | Unknown -> told := ("?", "") :: !told
  in
  let sees what expected =
    settle (fun () -> List.length !told >= List.length expected);
    equal what expected (List.rev !told);
    told := []
  in
  ignore (insert c (id "before"));
  let h = watch c hear in
  ignore (insert_many c [ id "a"; id "b" ]);
  sees "documents that are new, and none from before" [ ("inserted", "a"); ("inserted", "b") ];
  ignore (update c ~multi:false ~upsert:false (id "a") (set [ ("n", int 1) ]));
  ignore (update c ~multi:false ~upsert:false (id "a") (set [ ("n", int 1) ]));
  ignore (remove c (id "b"));
  sees "a change, but not where nothing changed" [ ("updated", "a"); ("removed", "b") ];
  failing (fun () -> ignore (insert c (id "ghost")));
  transaction (fun () -> ignore (insert c (id "c")); ignore (remove c (id "before")); equal "not before the end" [] !told);
  sees "a transaction" [ ("inserted", "c"); ("removed", "before") ];
  h.stop ();
  ignore (insert c (id "d"));
  equal "nothing after stop" [] !told

let whole_documents c ~settle =
  let told = ref [] in
  let hear what d = told := (what, Bson.to_string d) :: !told in
  let sees what expected =
    settle (fun () -> List.length !told >= List.length expected);
    equal what expected (List.rev !told);
    told := []
  in
  let person name age = doc [ ("_id", str name); ("age", int age); ("secret", int 7) ] in
  let age name n = ignore (update c ~multi:false ~upsert:false (id name) (set [ ("age", int n) ])) in
  ignore (insert c (person "ada" 36));
  let grown_up = doc [ ("age", doc [ ("$gte", int 18) ]) ] in
  let h =
    observe c
      (query ~selector:grown_up ~fields:(doc [ ("secret", int 0) ]) ())
      ~added:(hear "added")
      ~changed:(fun now before -> hear "changed" before; hear "to" now)
      ~removed:(hear "removed")
  in
  equal "what is there comes first, before it returns" [ ("added", "{_id: \"ada\", age: 36}") ] !told;
  told := [];
  age "ada" 37;
  sees "a change" [ ("changed", "{_id: \"ada\", age: 36}"); ("to", "{_id: \"ada\", age: 37}") ];
  ignore (update c ~multi:false ~upsert:false (id "ada") (set [ ("secret", int 8) ]));
  age "ada" 3;
  sees "nothing of what is not shown" [ ("removed", "{_id: \"ada\", age: 37}") ];
  h.stop ()

(* Many queries, some of them the same, some that begin and end meanwhile: each shows what it finds. *)
let any_queries c ~settle =
  let random = Random.State.make [| 7 |] in
  let any n = Random.State.int random n in
  let n order = doc [ ("n", int order); ("_id", int 1) ] in
  let near = ("at", doc [ ("$near", doc [ ("$geometry", at 7.03 50.) ]) ]) in
  let called v = doc [ ("name", str v) ] in
  ensure_index c ~name:"at" ~keys:(doc [ ("at", str "2dsphere") ]) ~unique:false ~sparse:false;
  let queries =
    [| query (); query ~selector:(doc [ ("room", int 1) ]) (); query ~selector:(doc [ ("room", int 2); ("n", doc [ ("$gt", int 4) ]) ]) ();
       query ~selector:(doc [ ("room", doc [ ("$in", Bson.array [ int 0; int 2 ]) ]) ]) ~sort:(n 1) ~limit:3 ();
       query ~sort:(n (-1)) ~skip:2 ~limit:2 ~fields:(doc [ ("room", int 0) ]) ();
       query ~selector:(doc [ ("$or", Bson.array [ doc [ ("room", int 1) ]; doc [ ("n", int 3) ] ]) ]) ~sort:(n 1) ~skip:1 ();
       query ~selector:(doc [ near ]) ~limit:3 (); query ~selector:(doc [ ("room", int 1); near ]) ~skip:1 ~limit:2 ();
       query ~selector:(called "ADA") (); query ~selector:(called "ADA") ~collation:in_any_case ();
       query ~sort:(doc [ ("name", int 1); ("_id", int 1) ]) ~limit:3 ~collation:in_any_case ();
       query ~sort:(n 1) ~skip:1 ~limit:3 ~fields:(doc [ ("room", int 1) ]) (); query ~selector:(doc [ near ]) ~limit:2 ~fields:(doc [ ("name", int 1) ]) ();
       query ~selector:(called "ADA") ~sort:(doc [ ("at.coordinates", int 1); ("_id", int 1) ]) ~fields:(doc [ ("n", int 1) ]) () |]
  in
  let any_query () = queries.(any (Array.length queries)) in
  (* an id can be anything, and those of two documents nearly the same *)
  let named n =
    let time = Bson.float (1766563300.25 +. float_of_int (n / 3)) in
    doc [ ("_id", match n mod 3 with 0 -> str (string_of_int n) | 1 -> time | _ -> doc [ ("at", time) ]) ]
  in
  let one () = named (any 15) in
  (* no two are as far away *)
  let name () = str [| "ada"; "ADA"; "Bob"; "bob" |].(any 4) in
  let move n = set [ ("room", int (any 3)); ("n", int (any 8)); ("name", name ()); ("at", at (7. +. (0.01 *. float_of_int (any 8)) +. (0.0001 *. float_of_int n)) 50.) ] in
  let write () =
    match any 5 with
    | 0 -> ignore (remove c (one ()))
    | 1 -> ignore (update c ~multi:true ~upsert:false (doc [ ("room", int (any 3)) ]) (doc [ ("$inc", doc [ ("n", int (any 3 - 1)) ]) ]))
    | _ -> let n = any 15 in ignore (update c ~multi:false ~upsert:true (named n) (move n))
  in
  let view q =
    let seen = Hashtbl.create 16 in
    let put d = Hashtbl.replace seen (Bson.get d "_id") (Bson.to_string d) in
    let h = observe c q ~added:put ~changed:(fun now _ -> put now) ~removed:(fun d -> Hashtbl.remove seen (Bson.get d "_id")) in
    let list = ref [] in
    let all = subscribe c q (fun docs -> list := List.map Bson.to_string docs) in
    let there = ref 0 in
    let number = observe_count ?collation:q.collation c q.selector (( := ) there) in
    (q, (seen, list, there), { Backend.stop = (fun () -> h.stop (); all.stop (); number.stop ()) })
  in
  (* as a list, as what the single changes have made, and how many there are without the window *)
  let shown (seen, list, there) = (!list, List.sort compare (List.of_seq (Hashtbl.to_seq_values seen)), !there) in
  let found q = let all = List.map Bson.to_string (find c q) in (all, List.sort compare all, List.length (find c { q with skip = 0; limit = 0 })) in
  let views = Array.init 10 (fun _ -> view (any_query ())) in
  for round = 1 to 60 do
    for _ = 0 to any 4 do write () done;
    if any 3 = 0 then begin
      let at = any (Array.length views) in
      let _, _, (h : Backend.handle) = views.(at) in
      h.stop ();
      views.(at) <- view (any_query ())
    end;
    Array.iter
      (fun (q, seen, _) ->
        settle (fun () -> shown seen = found q);
        equal (Printf.sprintf "round %d" round) (found q) (shown seen))
      views
  done;
  Array.iter (fun (_, _, (h : Backend.handle)) -> h.stop ()) views

let window c ~settle =
  let seen = Hashtbl.create 8 in
  let ranks () = List.sort compare (Hashtbl.fold (fun _ d acc -> Option.get (Bson.get_int d "n") :: acc) seen []) in
  let sees what expected =
    settle (fun () -> ranks () = expected);
    equal what expected (ranks ())
  in
  let add n = ignore (insert c (doc [ ("_id", str (string_of_int n)); ("n", int n) ])) in
  List.iter add [ 10; 20; 30 ];
  let h =
    observe_changes c
      (query ~sort:(doc [ ("n", int 1) ]) ~limit:2 ())
      ~added:(Hashtbl.replace seen)
      ~changed:(fun _ _ _ -> ())
      ~removed:(Hashtbl.remove seen)
  in
  equal "the first two" [ 10; 20 ] (ranks ());
  add 5;
  sees "one comes in, another falls out" [ 5; 10 ];
  ignore (remove c (doc [ ("n", int 5) ]));
  sees "the next one moves up" [ 10; 20 ];
  h.stop ()

let without_transactions db ~settle =
  let on name check = check (collection db name) in
  on "crud" crud;
  on "updates" updates;
  on "many" many;
  on "several" several;
  on "upserts" upserts;
  on "one_found" one_found;
  on "wide" wide;
  on "counting" counting;
  on "parts" parts;
  on "large" large;
  on "limits" limits;
  pipelines db;
  on "indexes" indexes;
  on "more_indexes" more_indexes;
  on "columns" columns;
  on "collations" collations;
  on "places" places;
  on "validator" validator;
  on "schemas" schemas;
  files db;
  on "window" (window ~settle)

module Typed_documents = struct
  open Burrow_sift
  module Db = Typed.Make (Burrow_db)

  type fox = { id : string; mail : string; city : string option; dens : string list; rank : int }

  let mail = Sift.(req "mail" (email string)) and city = Sift.(opt "city" string) and dens = Sift.(opt_list "dens" string) and rank = Sift.(dft "rank" (min_i 1 int) 1)

  let codec =
    Sift.(
      record (fun id mail city dens rank -> { id; mail; city; dens; rank })
      |> field doc_id (fun f -> f.id) |> field mail (fun f -> f.mail) |> field city (fun f -> f.city) |> field dens (fun f -> f.dens)
      |> field rank (fun f -> f.rank) |> seal)

  let foxes indexes = Collection.v ~indexes "typed" codec

  let check db =
    let ours c = List.sort compare (List.filter Index.is_declared (index_names (Db.collection c))) in
    let c = Db.open_ (collection db) (foxes Index.[ unique (asc mail); desc rank ]) in
    equal "the indexes that are declared" [ "fx_m_rank_-1"; "fx_u_mail_1" ] (ours c);
    let c = Db.open_ (collection db) (foxes Index.[ unique (asc mail); unique (asc dens) ]) in
    equal "one that is no longer declared is gone" [ "fx_u_mail_1"; "fx_up_dens_1" ] (ours c);
    let ada = Db.create c { id = ""; mail = "ada@x.io"; city = Some "Oslo"; dens = [ "rock"; "root" ]; rank = 2 } in
    let bob = { id = "bob"; mail = "bob@x.io"; city = None; dens = []; rank = 1 } in
    ignore (insert (Db.collection c) (doc [ ("_id", str "cy"); ("mail", str "cy@x.io") ]));
    equal "ids" [ "bob" ] (Db.insert_many c [ bob ]);
    let ids where = List.map (fun f -> f.id) (Db.find c ~where ~sort:(Sort.asc mail) ()) in
    equal "all of them" [ ada.id; "bob"; "cy" ] (ids []);
    equal "a document without the field has its default" [ "bob"; "cy" ] (ids [ Filter.eq rank 1 ]);
    equal "or None" [ "bob"; "cy" ] (ids [ Filter.eq city None ]);
    equal "or an empty list" [ "bob"; "cy" ] (ids [ Filter.eq dens [] ]);
    let why f = match f () with exception Sift.Invalid errors -> List.map (fun (e : Sift.error) -> (e.path, e.code)) errors | _ -> [] in
    equal "a value that somebody has" [ ([ "mail" ], "taken") ] (why (fun () -> Db.insert c { bob with id = ""; dens = [ "x" ] }));
    equal "also by a change" [ ([ "dens" ], "taken") ] (why (fun () -> Db.update c ~where:[ Filter.eq Sift.doc_id "bob" ] (Update.push dens "root")));
    equal "all that is wrong" [ ([ "mail" ], "pattern"); ([ "rank" ], "min") ] (why (fun () -> Db.save c { bob with mail = "?"; rank = 0 }));
    refused "whoever writes without the type meets its rules, too" 121 (fun () -> insert (Db.collection c) (doc [ ("mail", int 1) ]));
    let moved = { ada with city = None; rank = 5 } in
    equal "a change of one value" 1 (Db.update c ~where:[ Filter.eq Sift.doc_id ada.id ] (Update.between codec ada moved));
    equal "is that value" (Some moved) (Db.find_one c ~where:[ Filter.gt rank 1 ] ());
    equal "saved" moved { (Db.save c { moved with rank = 7 }) with rank = 5 };
    equal "of a list what lies in it" [ "rock"; "root" ] (List.sort compare (Db.distinct c (Sift.each dens) ()));
    equal "removed" 2 (Db.remove c ~where:[ Filter.lt rank 7 ]);
    equal "left" 1 (Db.count c ())
end

let named db =
  let others = collection_names db in
  ignore (insert (collection db "named") (person "ada"));
  ignore (find (collection db "never_written") (query ()));
  equal "one is there with its first document" (List.sort compare ("named" :: others)) (collection_names db)

let run ?(settle = fun _ -> ()) db =
  named db;
  let on name check = check (collection db name) in
  Typed_documents.check db;
  without_transactions db ~settle;
  creating db;
  indexes_in_transactions db;
  on "transactions" transactions;
  on "reading_on_in_transactions" reading_on_in_transactions;
  on "refused_inside" refused_inside;
  on "live" (live ~settle);
  on "lists" (lists ~settle);
  on "how_many" (how_many ~settle);
  on "own_collation" (own_collation ~settle);
  on "whole_documents" (whole_documents ~settle);
  on "any_queries" (any_queries ~settle);
  on "each_change" (each_change ~settle)

(* what several fibers do at the same time, which takes a scheduler *)
let together db =
  let c = collection db "together" in
  let counter = id "counter" in
  let read () = Option.bind (find_one c (Backend.query ~selector:counter ())) (fun d -> Bson.get_int d "n") in
  let add_one () =
    transaction (fun () ->
        let n = Option.value ~default:0 (read ()) in
        Eio.Fiber.yield ();
        ignore (update c ~multi:false ~upsert:true counter (set [ ("n", int (n + 1)) ])))
  in
  Eio.Fiber.all (List.init 10 (fun _ -> add_one));
  equal "what a transaction has read is still so when it commits" (Some 10) (read ());
  let state s = doc [ ("state", str s) ] in
  let work = insert_many c (List.init 40 (fun _ -> state "new")) in
  let rec worker taken =
    match find_and_update c (state "new") (set [ ("state", str "taken") ]) with
    | None -> taken
    | Some d -> Eio.Fiber.yield (); worker (Option.get (Bson.get_string d "_id") :: taken)
  in
  let taken = Eio.Fiber.List.map (fun _ -> worker []) (List.init 8 Fun.id) in
  equal "everything in a queue is taken, and once" (List.sort compare work) (List.sort compare (List.concat taken));
  (* as when somebody who sends a file hangs up *)
  let files = Files.bucket ~name:"given_up" ~chunk_size:100 (collection db) and parts = ref 0 and there = ref 0 in
  let in_all name = count (collection db ("given_up." ^ name)) (doc []) in
  let next () =
    incr parts;
    if !parts <= 3 then Some (String.make 100_000 'x') else begin there := in_all "chunks"; Eio.Fiber.await_cancel () end
  in
  Eio.Fiber.first (fun () -> ignore (Files.write files next)) (fun () -> while !there = 0 do Eio_unix.sleep 0.001 done);
  equal "nothing stays of a file that is given up while it comes" [ 0; 0 ] [ in_all "files"; in_all "chunks" ]
