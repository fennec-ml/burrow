(* What can be said of an index, which two are alike, and one that is hidden. *)
open Support

let make run ?(more = []) specs = run ([ ("createIndexes", s "c"); ("indexes", l (List.map (fun (key, name, options) -> d ([ ("key", d [ (key, i 1) ]); ("name", s name) ] @ options)) specs)) ] @ more)
let expiring = ("expireAfterSeconds", i 60)

let%test_unit "what can be said of one" =
  with_client (fun _ run ->
      let make = make run in
      ignore (make [ ("n", "n_1", [ ("sparse", i 0); ("background", i 1); ("dropDups", yes); ("ns", s "t.x") ]) ]);
      check_eq "listed" ~show:Bson.to_string
        ~expected:(l [ d [ ("v", i 2); ("key", d [ ("_id", i 1) ]); ("name", s "_id_") ]; d [ ("v", i 2); ("key", d [ ("n", i 1) ]); ("name", s "n_1"); ("background", yes); ("sparse", Bool false) ] ])
        ~got:(l (batch (run [ ("listIndexes", s "c") ])));
      refused 197 (fun () -> make [ ("m", "m_1", [ ("uniq", yes) ]) ]);
      is "passes over it when told to" "numIndexesAfter" (i 3) (make ~more:[ ("ignoreUnknownIndexOptions", yes) ] [ ("m", "m_1", [ ("uniq", yes) ]) ]);
      List.iter (fun (code, field) -> refused code (fun () -> make [ ("x", "x_1", [ field ]) ])) [ (67, ("v", i 3)); (14, ("v", s "2")); (14, ("hidden", i 1)); (14, ("unique", s "x")) ];
      is "that of the _id is there" "note" (s "all indexes already exist") (make [ ("_id", "any", []) ]);
      List.iter (fun field -> refused 197 (fun () -> make [ ("_id", "_id_", [ field ]) ])) [ ("unique", yes); ("hidden", Bool false); expiring ];
      refused 2 (fun () -> make [ ("x", "_id_", []) ]);
      let storage engine = ("storageEngine", d [ (engine, d []) ]) in
      ignore (make [ ("x", "x_1", [ storage "wiredTiger"; ("bucketSize", i 1) ]) ]);
      refused 72 (fun () -> make [ ("y", "y_1", [ storage "other" ]) ]);
      let first key = run [ ("create", s "new"); ("idIndex", d [ ("key", d [ (key, i 1) ]); ("name", s "_id_") ]); storage "wiredTiger" ] in
      refused 2 (fun () -> first "a");
      ignore (first "_id"))

let%test_unit "so many and no more" =
  with_client (fun _ run ->
      let some ?(on = "c") ?(each = 1) from last =
        let one k = let name = Printf.sprintf "f%d" (k / each) in d [ ("key", d [ (name, i 1) ]); ("name", s name) ] in
        run [ ("createIndexes", s on); ("indexes", l (List.init (last - from + 1) (fun k -> one (k + from)))) ]
      in
      refused 67 (fun () -> some 1 64);
      check "nothing is made then" (batch (run [ ("listCollections", i 1) ]) = []);
      is "one is there already" "numIndexesAfter" (i 64) (some 1 63);
      is "those that are there are no more" "note" (s "all indexes already exist") (some 1 63);
      let too_many = ( = ) (Query.Refused.Refused (67, "add index fails, too many indexes for t.c key:{f64: 1}")) in
      check_raises "one more" too_many (fun () -> some 64 64);
      check_raises "or very many" too_many (fun () -> some 1 50_000);
      refused 68 (fun () -> some ~on:"others" ~each:2 2 50_000);
      ignore (run [ ("create", s "clustered"); ("clusteredIndex", d [ ("key", d [ ("_id", i 1) ]); ("unique", yes) ]) ]);
      is "in a clustered one the documents are not counted" "numIndexesAfter" (i 64) (some ~on:"clustered" 1 64);
      refused 67 (fun () -> some ~on:"clustered" 65 65))

let%test_unit "the documents of a clustered collection are an index where they are listed, and nowhere else" =
  with_client (fun _ run ->
      ignore (run [ ("create", s "c"); ("clusteredIndex", d [ ("key", d [ ("_id", i 1) ]); ("unique", yes) ]) ]);
      ignore (run [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("a", i 1) ]); ("name", s "a_1") ] ]) ]);
      let names what command = check_eq what ~show:(String.concat " ") ~got:(List.map (fun index -> Option.get (Bson.get_string index "name")) (batch (run command))) in
      names "listed" [ ("listIndexes", s "c") ] ~expected:[ "_id_"; "a_1" ];
      names "how often used" [ ("aggregate", s "c"); ("pipeline", l [ d [ ("$indexStats", d []) ] ]); ("cursor", d []) ] ~expected:[ "a_1" ];
      is "of the collection" "nindexes" (i 2) (run [ ("collStats", s "c") ]);
      is "of the database" "indexes" (Bson.Int64 1L) (run [ ("dbStats", i 1) ]))

let%test_unit "which fields a wildcard stands for" =
  with_client (fun _ run ->
      let make ?(name = "w") key fields = run [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d key); ("name", s name); ("wildcardProjection", fields) ] ]) ] in
      let all = [ ("$**", i 1) ] in
      let some = d [ ("a", yes); ("_id", no) ] in
      ignore (make all some);
      is "listed" "cursor.firstBatch.1.wildcardProjection" some (run [ ("listIndexes", s "c") ]);
      is "the same in other words" "note" (s "all indexes already exist") (make all (d [ ("a", i 1) ]));
      is "another" "numIndexesAfter" (i 3) (make ~name:"others" all (d [ ("a", i 0) ]));
      is "beside a field of its own" "numIndexesAfter" (i 4) (make ~name:"two" (("b", i 1) :: all) (d [ ("b", i 0) ]));
      List.iter
        (fun (code, key, fields) -> refused code (fun () -> make ~name:"wrong" key fields))
        [ (14, all, i 1); (9, all, d []); (2, [ ("a", i 1) ], some); (9, [ ("a.$**", i 1) ], some); (31254, all, d [ ("a", i 1); ("b", i 0) ]); (51271, all, d [ ("a", s "$b") ]);
          (7246208, ("a", i 1) :: all, some); (7246210, ("b", i 1) :: all, d [ ("a", i 0) ]) ])

let%test_unit "one of texts" =
  Burrow_text.install ();
  with_client (fun _ run ->
      let make ?(on = s "text") options = run [ ("createIndexes", s "c"); ("indexes", l [ d ([ ("key", d [ ("a", on) ]); ("name", s "words") ] @ options) ]) ] in
      List.iter
        (fun (code, option) -> refused code (fun () -> make [ option ]))
        [ (14, ("weights", i 1)); (67, ("weights", d [ ("a", i 0) ])); (67, ("default_language", s "x")); (14, ("language_override", i 1)); (67, ("textIndexVersion", i 4)) ];
      refused 67 (fun () -> make ~on:(i 1) [ ("weights", d [ ("a", i 1) ]) ]);
      ignore (make [ ("weights", d [ ("a", i 2); ("b", i 5) ]); ("default_language", s "german") ]);
      let listed = run [ ("listIndexes", s "c") ] in
      is "what counts more" "cursor.firstBatch.1.weights" (d [ ("a", i 2); ("b", i 5) ]) listed;
      is "the language" "cursor.firstBatch.1.default_language" (s "german") listed)

let%test_unit "which are alike" =
  with_client (fun _ run ->
      let make = make run in
      ignore (make [ ("n", "n_1", []) ]);
      is "the same again" "note" (s "all indexes already exist") (make [ ("n", "n_1", [ ("background", yes) ]) ]);
      let refused code why specs =
        let say = function Query.Refused.Refused (c, text) -> c = code && String.starts_with ~prefix:why text | _ -> false in
        check_raises why say (fun () -> make specs)
      in
      refused 85 "Index already exists with a different name: n_1" [ ("n", "other", []) ];
      refused 85 "An equivalent index already exists with a different name and options." [ ("n", "other", [ expiring ]) ];
      refused 85 "An equivalent index already exists with the same name but different options." [ ("n", "n_1", [ expiring ]) ];
      refused 86 "An existing index has the same name as the requested index." [ ("n", "n_1", [ ("unique", yes) ]) ];
      refused 86 "An existing index has the same name as the requested index." [ ("m", "n_1", []) ];
      refused 68 "Identical index already exists: m_1" [ ("m", "m_1", []); ("m", "m_1", []) ];
      is "one that refuses duplicates is another" "numIndexesAfter" (i 3) (make [ ("n", "unique", [ ("unique", yes) ]) ]))

let%test_unit "one that is hidden" =
  with_client (fun _ run ->
      ignore (run [ ("insert", s "c"); ("documents", l [ d [ ("_id", i 1); ("n", i 1) ] ]) ]);
      ignore (make run [ ("n", "n_1", [ ("hidden", yes); ("unique", yes) ]) ]);
      let find = [ ("find", s "c"); ("filter", d [ ("n", i 1) ]) ] in
      is "is listed" "cursor.firstBatch.1.hidden" yes (run [ ("listIndexes", s "c") ]);
      is "is not used" "queryPlanner.winningPlan.stage" (s "COLLSCAN") (run [ ("explain", d find) ]);
      refused 2 (fun () -> run (find @ [ ("hint", s "n_1") ]));
      is "but obeyed" "writeErrors.0.code" (i 11000) (run [ ("insert", s "c"); ("documents", l [ d [ ("n", i 1) ] ]) ]);
      let show = run [ ("collMod", s "c"); ("index", d [ ("keyPattern", d [ ("n", i 1) ]); ("hidden", no) ]) ] in
      is "it was" "hidden_old" yes show;
      is "and is no more" "hidden_new" no show;
      check "used again" (get "queryPlanner.winningPlan.stage" (run [ ("explain", d find) ]) <> s "COLLSCAN"))

let%test_unit "one becomes unique" =
  with_client (fun server run ->
      let ask = Client.ask (server.connect ()) ~db:"t" in
      let change ?(more = []) options = ask ([ ("collMod", s "c"); ("index", d (("name", s "n_1") :: options)) ] @ more) in
      let on option = (option, yes) and dry = [ ("dryRun", yes) ] in
      let insert id n = run [ ("insert", s "c"); ("documents", l [ d [ ("_id", i id); ("n", i n) ] ]) ] in
      ignore (make run [ ("n", "n_1", []) ]);
      List.iter (fun (id, n) -> ignore (insert id n)) [ (1, 1); (2, 2); (3, 1) ];
      List.iter
        (fun (code, options, more) -> is (Bson.to_string (d options)) "code" (i code) (change ~more options))
        [ (72, [ on "unique" ], []); (72, [ on "prepareUnique"; on "hidden" ], []); (72, [ on "unique"; on "forceNonUnique" ], []); (2, [ ("unique", no) ], []);
          (2, [ ("forceNonUnique", no) ], []); (72, [ on "prepareUnique" ], dry) ];
      is "of no index" "code" (i 72) (ask (("collMod", s "c") :: dry));
      let answers ?more what expected options =
        check_eq what ~show:Bson.to_string ~equal:Bson.equal ~expected:(d (expected @ [ ("ok", i 1) ])) ~got:(change ?more options)
      in
      answers "is prepared" [ ("prepareUnique_old", no); ("prepareUnique_new", yes) ] [ on "prepareUnique" ];
      is "no other comes" "writeErrors.0.code" (i 11000) (insert 4 1);
      let alike = change [ on "unique" ] in
      is "two are in the way" "code" (i 359) alike;
      is "which" "violations" (l [ d [ ("ids", l [ i 1; i 3 ]) ] ]) alike;
      ignore (run [ ("delete", s "c"); ("deletes", l [ d [ ("q", d [ ("_id", i 3) ]); ("limit", i 1) ] ]) ]);
      answers "could be" [] ~more:dry [ on "unique" ];
      answers "is unique" [ ("unique_new", yes) ] [ on "unique" ];
      answers "is it already" [] [ on "unique" ];
      is "is listed" "cursor.firstBatch.1" (d [ ("v", i 2); ("key", d [ ("n", i 1) ]); ("name", s "n_1"); ("unique", yes) ]) (run [ ("listIndexes", s "c") ]);
      answers "is it no more" [ ("forceNonUnique_new", yes) ] [ on "forceNonUnique" ];
      is "another comes" "n" (i 1) (insert 4 1))

let%test_unit "a stream is told what changed of one" =
  with_client (fun _ run ->
      ignore (make run [ ("n", "n_1", [ expiring ]) ]);
      let stream = run [ ("aggregate", s "c"); ("pipeline", l [ d [ ("$changeStream", d [ ("showExpandedEvents", yes) ]) ] ]); ("cursor", d []) ] in
      ignore (run [ ("collMod", s "c"); ("index", d [ ("name", s "n_1"); ("expireAfterSeconds", i 5); ("hidden", yes) ]); ("validationLevel", s "moderate") ]);
      let event = List.hd (batch (run [ ("getMore", cursor stream); ("collection", s "c") ])) in
      is "what" "operationDescription"
        (d [ ("index", d [ ("name", s "n_1"); ("expireAfterSeconds", i 5); ("hidden", yes) ]); ("validationLevel", s "moderate") ]) event;
      is "how it was" "stateBeforeChange.indexOptions" (d [ ("expireAfterSeconds", i 60); ("hidden", no) ]) event)

let () = exit (run ())
