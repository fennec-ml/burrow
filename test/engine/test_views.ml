(* Views are read like collections: whatever reads puts its stages behind theirs, and finds an index for all of them. *)
open Support

let people = List.init 100 (fun n -> d [ ("_id", i n); ("age", i n); ("city", s (if n mod 2 = 0 then "Bonn" else "Ulm")); ("name", s (Printf.sprintf "p%02d" n)) ])
let is_ field v = d [ ("$match", d [ (field, v) ]) ]
let adults = Kind.view ~on:"t" [ is_ "age" (d [ ("$gte", i 18) ]) ]

let with_views f =
  with_docs people (fun db c ->
      let view name kind = let v = Engine.collection db name in Engine.create_collection db v ~kind (); v in
      let adults = view "adults" adults in
      f db c adults (view "names" (Kind.view ~on:"adults" [ is_ "city" (s "Bonn"); d [ ("$project", d [ ("name", i 1) ]) ] ])))

let%test_unit "all that reads" =
  with_views (fun db _ adults names ->
      let bonn = d [ ("city", s "Bonn") ] in
      check_ids "find" [ "98"; "96" ] (Engine.find db adults ~sort:(d [ ("age", down) ]) ~limit:2 bonn);
      check_docs "a view on it" [ d [ ("_id", i 20); ("name", s "p20") ] ] (Engine.find db names ~skip:1 ~limit:1 all);
      check_docs "a projection" [ d [ ("age", i 18) ] ] (Engine.find db adults ~limit:1 ~fields:(d [ ("_id", i 0); ("age", i 1) ]) all);
      check "one" (Engine.find_one db adults (d [ ("_id", i 17) ]) = None);
      check "count" (Engine.count db adults bonn = 41 && Engine.count db names all = 41 && Engine.count db names (d [ ("_id", i 3) ]) = 0);
      check "distinct" (List.sort compare (Engine.distinct db adults "city" all) = [ s "Bonn"; s "Ulm" ]);
      check_docs "aggregate" [ d [ ("n", i 82) ] ] (Engine.aggregate db adults [ d [ ("$count", s "n") ] ]);
      check_ids "natural order" [ "99" ] (Engine.find db adults ~sort:(d [ ("$natural", down) ]) ~limit:1 all);
      let cursor = Engine.cursor db ~limit:5 adults all in
      check_ids "in parts" [ "18"; "19" ] (Engine.next cursor 2);
      check "encoded" (List.map Codec.decode (Engine.next_encoded cursor ~docs:2 ~bytes:max_int) = [ List.nth people 20; List.nth people 21 ]);
      check_ids "the last" [ "22" ] (Engine.next cursor 2);
      check "the end" (Engine.at_end cursor))

let%test_unit "an index of the collection serves them" =
  with_views (fun db c adults names ->
      index db c [ ("age", up) ];
      index db c [ ("city", up); ("age", up) ];
      let used v q = Option.value ~default:"none" (Bson.get_string (Engine.explain db v (d q)) "indexName") in
      check_eq "for its own condition" ~show:Fun.id ~expected:"age_1" ~got:(used adults []);
      check_eq "with that of the query" ~show:Fun.id ~expected:"city_1_age_1" ~got:(used adults [ ("city", s "Ulm") ]);
      check_eq "with those of two views, and behind a projection" ~show:Fun.id ~expected:"city_1_age_1" ~got:(used names [ ("name", s "p20") ]);
      index db c [ ("user.name", up) ];
      let hidden = Engine.collection db "hidden" in
      Engine.create_collection db hidden ~kind:(Kind.view ~on:"t" [ d [ ("$project", d [ ("user.password", i 0) ]) ] ]) ();
      check_eq "beside a part that is hidden" ~show:Fun.id ~expected:"user.name_1" ~got:(used hidden [ ("user.name", s "ada") ]);
      check_eq "but not for that part" ~show:Fun.id ~expected:"none" ~got:(used hidden [ ("user.password", s "secret") ]))

let%test_unit "other collections and views are joined with them" =
  with_views (fun db c _ _ ->
      let join from = d [ ("$lookup", d [ ("from", s from); ("localField", s "_id"); ("foreignField", s "_id"); ("as", s "it") ]) ] in
      let found n from = match Engine.aggregate db c [ is_ "_id" (i n); join from ] with [ one ] -> Option.get (Bson.get_list one "it") | _ -> [] in
      check_ids "inside" [ "20" ] (found 20 "names");
      check_ids "outside" [] (found 21 "names");
      let union = d [ ("$unionWith", d [ ("coll", s "names"); ("pipeline", l [ is_ "name" (s "p44") ]) ]) ] in
      check_ids "a union" [ "0"; "44" ] (Engine.aggregate db c [ d [ ("$limit", i 1) ]; union ]))

let%test_unit "nothing is written into one" =
  with_views (fun db _ adults _ ->
      let refuses f = refused 166 (fun () -> ignore (f ())) in
      refuses (fun () -> Engine.insert db adults (d []));
      refuses (fun () -> Engine.update db adults ~multi:true ~upsert:false all (set [ ("a", i 1) ]));
      refuses (fun () -> Engine.remove db adults all);
      refuses (fun () -> Engine.find_and_modify db adults all `Remove);
      refuses (fun () -> index db adults [ ("a", up) ]);
      refuses (fun () -> Engine.rename_collection db "adults" ~into:"others");
      refuses (fun () -> Engine.aggregate db adults [ d [ ("$out", s "names") ] ]);
      refuses (fun () -> Engine.observe db adults (Backend.query ()) ignore))

let%test_unit "what cannot be one" =
  with_views (fun db _ adults names ->
      let view name ~on stages = Engine.create_collection db (Engine.collection db name) ~kind:(Kind.view ~on stages) () in
      refused 167 (fun () -> view "x" ~on:"t" [ d [ ("$out", s "y") ] ]);
      refused 40324 (fun () -> view "x" ~on:"t" [ d [ ("$nothing", s "y") ] ]);
      refused 48 (fun () -> view "t" ~on:"adults" []);
      refused 48 (fun () -> view "adults" ~on:"t" []);
      view "adults" ~on:"t" [ is_ "age" (d [ ("$gte", i 18) ]) ];
      refused 5 (fun () -> view "x" ~on:"x" []);
      refused 5 (fun () -> Engine.modify db adults (d [ ("viewOn", s "names") ]));
      refused 5 (fun () -> Engine.modify db adults (d [ ("pipeline", l [ d [ ("$unionWith", s "names") ] ]) ]));
      Engine.modify db adults (d [ ("pipeline", l [ is_ "age" (d [ ("$gte", i 90) ]) ]) ]);
      check "another pipeline" (Engine.count db names all = 5);
      check "still of the collection" (Engine.kind adults = Kind.view ~on:"t" [ is_ "age" (d [ ("$gte", i 90) ]) ]);
      let deep n = "v" ^ string_of_int n in
      List.iter (fun n -> view (deep n) ~on:(if n = 1 then "t" else deep (n - 1)) []) (List.init 20 succ);
      refused 165 (fun () -> view (deep 21) ~on:(deep 20) []);
      check "19 above each other" (Engine.count db (Engine.collection db (deep 19)) all = 100);
      refused 165 (fun () -> Engine.count db (Engine.collection db (deep 20)) all))

let%test_unit "kept, and gone" =
  let dir = directory () in
  with_db ~dir (fun db ->
      List.iter (fun x -> ignore (Engine.insert db (Engine.collection db "t") x)) people;
      Engine.create_collection db (Engine.collection db "adults") ~kind:adults ());
  with_db ~dir (fun db ->
      let v = Engine.collection db "adults" in
      check "opened again" (Engine.kind v = adults && Engine.count db v all = 82);
      Engine.drop_collection db "adults";
      check "no longer" (Engine.kind v = Kind.ordinary && Engine.count db v all = 0);
      ignore (Engine.insert db v (d []));
      check "a collection now" (Engine.count db v all = 1))

let%test_unit "one that a transaction makes is its own until it is committed" =
  with_docs people (fun db _ ->
      let v = Engine.collection db "adults" in
      let tx = Engine.begin_txn db in
      Engine.create_collection db ~tx v ~kind:adults ();
      check "inside" (Engine.count db ~tx v all = 82);
      check "outside" (Engine.count db v all = 0 && Engine.collection_opt db "adults" = None);
      Engine.commit_txn db tx;
      check "then for all" (Engine.count db v all = 82);
      let tx = Engine.begin_txn db in
      Engine.modify db ~tx v (d [ ("pipeline", l []) ]);
      check "changed inside" (Engine.count db ~tx v all = 100 && Engine.count db v all = 82);
      Engine.abort_txn db tx;
      check "and given up" (Engine.count db v all = 82))
