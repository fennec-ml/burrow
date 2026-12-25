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

let%test_unit "a time series has none on the _id, and can get one as any other" =
  with_client (fun _ run ->
      ignore (run [ ("create", s "c"); ("timeseries", d [ ("timeField", s "at"); ("metaField", s "of") ]) ]);
      let make = make run and drop index = run [ ("dropIndexes", s "c"); ("index", index) ] in
      let listed what names = check_eq what ~show:Bson.to_string ~expected:(l (List.map s names)) ~got:(l (List.map (get "name") (batch (run [ ("listIndexes", s "c") ])))) in
      refused 2 (fun () -> make [ ("_id", "_id_", []) ]);
      refused 5979800 (fun () -> drop (s "_id_"));
      is "none to drop is no mistake" "nIndexesWas" (i 1) (drop (d [ ("_id", i 1) ]));
      is "one is made" "numIndexesAfter" (i 2) (make [ ("_id", "_id_1", [ ("hidden", yes) ]) ]);
      listed "and listed" [ "of_1_at_1"; "_id_1" ];
      ignore (run [ ("collMod", s "c"); ("index", d [ ("keyPattern", d [ ("_id", i 1) ]); ("hidden", Bson.Bool false) ]) ]);
      ignore (run [ ("insert", s "c"); ("documents", l (List.init 3 (fun n -> d [ ("at", Bson.Date (Int64.of_int n)); ("_id", i n) ]))) ]);
      let found = batch (run [ ("find", s "c"); ("filter", d [ ("_id", i 1) ]); ("hint", d [ ("_id", i 1) ]) ]) in
      check_eq "found by it" ~show:Bson.to_string ~expected:(l [ i 1 ]) ~got:(l (List.map (get "_id") found));
      is "dropped by its keys" "nIndexesWas" (i 2) (drop (d [ ("_id", i 1) ]));
      listed "and gone" [ "of_1_at_1" ])

let%test_unit "by its keys the first one is not dropped, and another one of the _id is" =
  with_client (fun _ run ->
      let drop v = run [ ("dropIndexes", s "c"); ("index", d [ ("_id", v) ]) ] in
      ignore (run [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("_id", s "hashed") ]); ("name", s "h") ] ]) ]);
      refused 72 (fun () -> drop (i 1));
      is "there is none that goes down" "nIndexesWas" (i 2) (drop (i (-1)));
      is "nor any more" "nIndexesWas" (i 2) (drop (s "hashed"));
      check_eq "the first one is left" ~show:string_of_int ~expected:1 ~got:(List.length (batch (run [ ("listIndexes", s "c") ]))))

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
      let too_many = ( = ) (Query.Refused.Refused (67, "add index fails, too many indexes for t.c key:{ f64: 1 }")) in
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

let%test_unit "one of columns" =
  with_client (fun _ run ->
      let some = d [ ("town", i 1); ("b.c", yes) ] in
      let make ?(on = "c") ?(key = d [ ("$**", s "columnstore") ]) ?(name = "beside") ?(fields = [ ("wildcardProjection", some) ]) options =
        run [ ("createIndexes", s on); ("indexes", l [ d ([ ("key", key); ("name", s name) ] @ fields @ options) ]) ]
      in
      ignore (run [ ("insert", s "c"); ("documents", l (List.init 50 (fun n -> d [ ("_id", i n); ("town", s (if n < 20 then "Rome" else "Oslo")) ]))) ]);
      is "one is made" "numIndexesAfter" (i 2) (make []);
      is "once" "note" (s "all indexes already exist") (make [ ("wildcardProjection", d [ ("b", d [ ("c", i 1) ]); ("town", i 1) ]) ] ~fields:[]);
      is "a collation is none of its business" "note" (s "all indexes already exist") (make [ ("collation", d [ ("locale", s "de") ]) ]);
      check_eq "listed" ~show:Bson.to_string
        ~expected:(d [ ("v", i 2); ("key", d [ ("$**", s "columnstore") ]); ("name", s "beside"); ("wildcardProjection", some) ])
        ~got:(List.nth (batch (run [ ("listIndexes", s "c") ])) 1);
      refused 86 (fun () -> make ~fields:[ ("wildcardProjection", d [ ("other", i 1) ]) ] []);
      let wrong code ?on ?key ?fields options = refused code (fun () -> make ?on ?key ~name:"other" ?fields options) in
      wrong 67 ~fields:[] [];
      let wrongly code fields = wrong code ~fields:[ ("wildcardProjection", fields) ] [] in
      wrongly 67 (d [ ("a", i 0) ]);
      wrongly 31254 (d [ ("a", i 1); ("b", i 0) ]);
      wrongly 9 (d []);
      wrongly 14 (i 1);
      List.iter (fun key -> wrong 67 ~key:(d key) []) [ [ ("a", s "columnstore") ]; [ ("a.$**", s "columnstore") ]; [ ("$**", s "columnstore"); ("a", i 1) ] ];
      List.iter (fun option -> wrong 67 [ option ]) [ ("unique", yes); ("sparse", yes); ("partialFilterExpression", d [ ("a", i 1) ]); expiring; ("v", i 1) ];
      ignore (run [ ("create", s "series"); ("timeseries", d [ ("timeField", s "at") ]) ]);
      wrong 67 ~on:"series" [];
      let count more = run ([ ("count", s "c"); ("query", d [ ("town", s "Rome") ]) ] @ more) in
      let by_its_keys = d [ ("$**", s "columnstore") ] in
      List.iter (fun hint -> is "counted by it" "n" (i 20) (count [ ("hint", hint) ])) [ s "beside"; by_its_keys ];
      let first = run [ ("find", s "c"); ("filter", d [ ("town", s "Oslo") ]); ("hint", s "beside"); ("limit", i 2) ] in
      check_eq "whoever wants documents gets them all the same" ~show:Bson.to_string ~expected:(l [ i 20; i 21 ]) ~got:(l (List.map (get "_id") (batch first)));
      refused 51174 (fun () -> run [ ("find", s "c"); ("hint", by_its_keys); ("min", d [ ("town", s "Rome") ]) ]);
      let checked = run [ ("validate", s "c") ] in
      is "looked at" "valid" yes checked;
      is "with a row for each" "keysPerIndex.beside" (i 50) checked;
      let change what = run [ ("collMod", s "c"); ("index", d (("name", s "beside") :: what)) ] in
      List.iter (fun what -> refused 67 (fun () -> change [ what ])) [ expiring; ("prepareUnique", yes) ];
      is "hidden" "hidden_new" yes (change [ ("hidden", yes) ]);
      refused 2 (fun () -> count [ ("hint", s "beside") ]);
      is "dropped by its keys" "nIndexesWas" (i 2) (run [ ("dropIndexes", s "c"); ("index", by_its_keys) ]))

let%test_unit "one of texts" =
  Burrow_text.install ();
  with_client (fun _ run ->
      let make ?(on = s "text") options = run [ ("createIndexes", s "c"); ("indexes", l [ d ([ ("key", d [ ("a", on) ]); ("name", s "words") ] @ options) ]) ] in
      List.iter
        (fun (code, option) -> refused code (fun () -> make [ option ]))
        [ (14, ("weights", i 1)); (67, ("weights", d [ ("a", i 0) ])); (67, ("default_language", s "x")); (14, ("language_override", i 1)); (67, ("textIndexVersion", i 0));
          (67, ("textIndexVersion", i 4)) ];
      refused 67 (fun () -> make ~on:(i 1) [ ("weights", d [ ("a", i 1) ]) ]);
      ignore (make [ ("weights", d [ ("a", i 2); ("b", i 5) ]); ("default_language", s "german") ]);
      let listed = run [ ("listIndexes", s "c") ] in
      is "what counts more" "cursor.firstBatch.1.weights" (d [ ("a", i 2); ("b", i 5) ]) listed;
      is "the language" "cursor.firstBatch.1.default_language" (s "german") listed)

let%test_unit "one of texts from an old database is made as they are now" =
  Burrow_text.install ();
  with_client (fun _ run ->
      let make version = run [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("a", s "text") ]); ("name", s "words"); ("textIndexVersion", version) ] ]) ] in
      ignore (run [ ("insert", s "c"); ("documents", l [ d [ ("a", s "Café") ] ]) ]);
      is "made" "numIndexesAfter" (i 2) (make (i 2));
      is "listed as it was" "cursor.firstBatch.1.textIndexVersion" (i 2) (run [ ("listIndexes", s "c") ]);
      is "with other accents" "n" (i 1) (run [ ("count", s "c"); ("query", d [ ("$text", d [ ("$search", s "cafe") ]) ]) ]);
      List.iter (fun version -> is "it is there" "note" (s "all indexes already exist") (make version)) [ i 1; Bson.Float 2.9; i 3 ])

let%test_unit "which are alike" =
  with_client (fun _ run ->
      let make = make run in
      ignore (make [ ("n", "n_1", []) ]);
      is "the same again" "note" (s "all indexes already exist") (make [ ("n", "n_1", [ ("background", yes) ]) ]);
      let refused code why specs =
        (* what is found out while it is built has a beginning of its own, see specifications.txt in ../conformance *)
        let told text = String.starts_with ~prefix:why text || String.starts_with ~prefix:"Index build failed: " text && String.ends_with ~suffix:why text in
        let say = function Query.Refused.Refused (c, text) -> c = code && told text | _ -> false in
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

(* where all but the first of the commands that a mongod refuses then are commands on the collection *)
let%test_unit "one that is being built is listed, and refuses what does not go together with it" =
  with_client (fun server run ->
      ignore (run [ ("insert", s "c"); ("documents", l (List.init 3000 (fun n -> d [ ("_id", i n); ("n", i n) ]))) ]);
      let e = Burrow.Databases.get server.databases "t" in
      let c = Burrow.Engine.collection e "c" and go_on, resolve = Eio.Promise.create () in
      let begun () = Burrow.Engine.index_names ~unfinished:true c <> [] in
      let build () =
        Burrow.Turns.taking
          (fun () -> if begun () then Eio.Promise.await go_on)
          (fun () -> Burrow.Engine.create_indexes e c [ Query.Key.spec ~name:"n_1" (d [ ("n", i 1) ]) ])
      in
      let meanwhile () =
        while not (begun ()) do Eio.Fiber.yield () done;
        is "listed" "cursor.firstBatch.1.name" (s "n_1") (run [ ("listIndexes", s "c") ]);
        is "in the statistics" "cursor.firstBatch.1.building" yes (run [ ("aggregate", s "c"); ("pipeline", l [ d [ ("$indexStats", d []) ] ]); ("cursor", d []) ]);
        is "in those of the collection" "indexBuilds" (l [ s "n_1" ]) (run [ ("collStats", s "c") ]);
        refused 2 (fun () -> run [ ("count", s "c"); ("hint", s "n_1") ]);
        refused 85 (fun () -> make run [ ("n", "other", []) ]);
        refused 12587 (fun () -> run [ ("collMod", s "c"); ("validator", d []) ]);
        refused 12587 (fun () -> run [ ("convertToCapped", s "c"); ("size", i 10_000) ]);
        refused 12587 (fun () -> run [ ("reIndex", s "c") ]);
        refused 50 (fun () -> make run ~more:[ ("maxTimeMS", i 20) ] [ ("n", "n_1", []) ]);
        Eio.Promise.resolve resolve ()
      in
      Eio.Fiber.both build meanwhile;
      is "it is there" "nIndexesWas" (i 2) (run [ ("dropIndexes", s "c"); ("index", s "n_1") ]);
      refused 50 (fun () -> make run ~more:[ ("maxTimeMS", i 1) ] (List.init 20 (fun k -> ("n", Printf.sprintf "n_%d" k, [ ("partialFilterExpression", d [ ("n", d [ ("$gt", i k) ]) ]) ]))));
      is "nothing is left" "cursor.firstBatch.1" Null (run [ ("listIndexes", s "c") ]))

let%test_unit "what is said if some are there already" =
  with_client (fun _ run ->
      let notes what expected specs = is what "note" expected (make run specs) in
      notes "a new one" Null [ ("a", "a_1", []) ];
      notes "one of them" (s "index already exists") [ ("a", "a_1", []); ("b", "b_1", []) ];
      notes "the first one" (s "index already exists") [ ("_id", "_id_", []); ("c", "c_1", []) ];
      notes "all of them" (s "all indexes already exist") [ ("a", "a_1", []); ("b", "b_1", []) ])

let%test_unit "a stream is told what changed of one" =
  with_client (fun _ run ->
      ignore (make run [ ("n", "n_1", [ expiring ]) ]);
      let stream = run [ ("aggregate", s "c"); ("pipeline", l [ d [ ("$changeStream", d [ ("showExpandedEvents", yes) ]) ] ]); ("cursor", d []) ] in
      ignore (run [ ("collMod", s "c"); ("index", d [ ("name", s "n_1"); ("expireAfterSeconds", i 5); ("hidden", yes) ]); ("validationLevel", s "moderate") ]);
      let event = List.hd (batch (run [ ("getMore", cursor stream); ("collection", s "c") ])) in
      is "what" "operationDescription"
        (d [ ("index", d [ ("name", s "n_1"); ("expireAfterSeconds", i 5); ("hidden", yes) ]); ("validationLevel", s "moderate") ]) event;
      is "how it was" "stateBeforeChange.indexOptions" (d [ ("expireAfterSeconds", i 60); ("hidden", no) ]) event)
