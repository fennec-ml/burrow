open Support

let insert ?(into = "c") docs = [ ("insert", s into); ("documents", l docs) ]
let find ?(from = "c") more = ("find", s from) :: more
let numbered n = List.init n (fun n -> d [ ("_id", i n); ("n", i (n mod 10)) ])

let%test_unit "writing" =
  with_client (fun _ run ->
      is "insert" "n" (i 3) (run (insert (numbered 3)));
      let again = run (insert [ d [ ("_id", i 9) ]; d [ ("_id", i 1) ]; d [ ("_id", i 10) ] ]) in
      is "up to the one that is there" "n" (i 1) again;
      is "which one" "writeErrors.0.index" (i 1) again;
      is "why" "writeErrors.0.code" (i 11000) again;
      let others = run (insert [ d [ ("_id", i 1) ]; d [ ("_id", i 10) ] ] @ [ ("ordered", Bson.bool false) ]) in
      is "or all others" "n" (i 1) others;
      let update more = run [ ("update", s "c"); ("updates", l (List.map d more)) ] in
      let set n = ("u", d [ ("$set", d [ ("n", i n) ]) ]) in
      let r = update [ [ ("q", d [ ("_id", i 0) ]); set 0 ]; [ ("q", d []); set 1; ("multi", yes) ]; [ ("q", d [ ("_id", i 77) ]); set 5; ("upsert", yes) ] ] in
      is "matched" "n" (i 7) r;
      is "modified" "nModified" (i 4) r;
      is "upserted" "upserted" (l [ d [ ("index", i 2); ("_id", i 77) ] ]) r;
      is "with filters" "nModified" (i 1)
        (ignore (run (insert [ d [ ("_id", s "a"); ("l", l [ i 1; i 5 ]) ] ]));
         update [ [ ("q", d [ ("_id", s "a") ]); ("u", d [ ("$set", d [ ("l.$[e]", i 0) ]) ]); ("arrayFilters", l [ d [ ("e", d [ ("$gt", i 3) ]) ] ]) ] ]);
      is "a pipeline" "nModified" (i 1) (update [ [ ("q", d [ ("_id", s "a") ]); ("u", l [ d [ ("$set", d [ ("z", d [ ("$size", s "$l") ]) ]) ] ]) ] ]);
      let bad = update [ [ ("q", d []); ("u", d [ ("$nope", d [ ("a", i 1) ]) ]) ]; [ ("q", d []); set 3 ] ] in
      is "a wrong one ends it" "writeErrors.0.code" (i 9) bad;
      is "before the next" "n" (i 0) bad;
      let modify more = run (("findAndModify", s "c") :: more) in
      let r = modify [ ("query", d [ ("_id", i 1) ]); ("update", d [ ("$inc", d [ ("n", i 1) ]) ]); ("fields", d [ ("_id", i 0) ]) ] in
      is "as it was" "value" (d [ ("n", i 1) ]) r;
      is "there was one" "lastErrorObject.updatedExisting" yes r;
      is "as it is" "value.n" (i 3) (modify [ ("query", d [ ("_id", i 1) ]); ("update", d [ ("$inc", d [ ("n", i 1) ]) ]); ("new", yes) ]);
      is "new" "lastErrorObject.upserted" (i 500) (modify [ ("query", d [ ("_id", i 500) ]); ("update", d [ ("$set", d [ ("n", i 1) ]) ]); ("upsert", yes) ]);
      is "removed" "value._id" (i 500) (modify [ ("query", d [ ("_id", i 500) ]); ("remove", yes) ]);
      is "nothing there" "value" Null (modify [ ("query", d [ ("_id", i 500) ]); ("remove", yes) ]);
      let delete q limit = run [ ("delete", s "c"); ("deletes", l [ d [ ("q", d q); ("limit", i limit) ] ]) ] in
      is "one" "n" (i 1) (delete [ ("n", i 1) ] 1);
      is "all" "n" (i 6) (delete [] 0);
      is "a collection that is not there" "n" (i 0) (run [ ("delete", s "none"); ("deletes", l [ d [ ("q", d []); ("limit", i 0) ] ]) ]))

let%test_unit "what findAndModify shows" =
  with_client (fun _ run ->
      ignore (run (insert [ d [ ("_id", i 1); ("a", l [ i 1; i 2; i 3 ]); ("n", i 1) ] ]));
      let shown ?(query = [ ("a", i 2) ]) fields more =
        run ([ ("findAndModify", s "c"); ("query", d query); ("update", d [ ("$set", d [ ("n", i 5) ]) ]); ("fields", d fields) ] @ more)
      in
      let first = [ ("a.$", i 1) ] and above = ("$expr", d [ ("$gt", l [ s "$n"; i 0 ]) ]) in
      is "by a variable" "value" (d [ ("_id", i 1); ("v", i 7) ]) (shown [ ("v", s "$$x") ] [ ("let", d [ ("x", i 7) ]) ]);
      is "the element that was meant" "value" (d [ ("_id", i 1); ("a", l [ i 2 ]) ]) (shown first []);
      refused 224 (fun () -> shown first [] ~query:[ ("a", i 2); above ]);
      refused 224 (fun () -> shown first [] ~query:[ ("a", i 99); above ]);
      refused 2 (fun () -> shown first [ ("new", yes) ]))

let%test_unit "a mistake says whether a statement was being carried out, and where" =
  with_client (fun _ run ->
      let list = l [ d [ ("a", l []) ]; d [ ("a", i 1) ] ] in
      ignore (run (insert [ d [ ("_id", i 1); ("k", i 1); ("t", d [ ("x", s "a") ]); ("l", list) ]; d [ ("_id", i 2); ("k", i 2) ] ]));
      ignore (run [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("k", i 1) ]); ("name", s "k_1"); ("unique", yes) ] ]) ]);
      let says what why answer = is what "writeErrors.0.errmsg" (s why) answer in
      let update change = run [ ("update", s "c"); ("updates", l [ d [ ("q", d [ ("_id", i 1) ]); ("u", d [ change ]) ] ]) ] in
      let there = "E11000 duplicate key error collection: t.c index: k_1 dup key: { k: 2 }" and during what = "Plan executor error during " ^ what ^ " :: caused by :: " in
      says "nothing but the document was wrong" there (run (insert [ d [ ("_id", i 3); ("k", i 2) ] ]));
      says "in an update" (during "update" ^ there) (update ("$set", d [ ("k", i 2) ]));
      says "at this field" (during "update" ^ "Cannot apply $inc to a value of non-numeric type. {_id: 1} has the field 'x' of non-numeric type string")
        (update ("$inc", d [ ("t.x", i 1) ]));
      says "in this element" (during "update" ^ "The field 'l.1.a' must be an array but is of type int in document {_id: 1}")
        (update ("$push", d [ ("l.$[].a", i 1) ]));
      says "where there is no way on" (during "update" ^ "Cannot use the part (b) of (t.x.b) to traverse the element ({x: \"a\"})")
        (update ("$pull", d [ ("t.x.b", i 1) ]));
      says "nothing was begun" "Cannot increment with non-numeric argument: {t.x: \"b\"}" (update ("$inc", d [ ("t.x", s "b") ]));
      match run [ ("findAndModify", s "c"); ("query", d [ ("_id", i 1) ]); ("update", d [ ("k", i 2) ]) ] with
      | exception Query.Refused.Refused (11000, why) -> check_eq "in the only one" ~expected:(during "findAndModify" ^ there) ~got:why
      | answer -> fail (Bson.to_string answer))

let%test_unit "reading, in batches" =
  with_client (fun server run ->
      ignore (run (insert (numbered 250)));
      let first = run (find []) in
      check_eq "the first" ~show:string_of_int ~expected:101 ~got:(List.length (batch first));
      is "from where" "cursor.ns" (s "t.c") first;
      let more = [ ("getMore", cursor first); ("collection", s "c"); ("batchSize", i 100) ] in
      check_eq "the next, through another connection" ~show:string_of_int ~expected:100
        ~got:(List.length (batch (Client.run (server.connect ()) ~db:"t" more)));
      let last = run more in
      check_eq "the last" ~show:string_of_int ~expected:49 ~got:(List.length (batch last));
      is "says so" "cursor.id" (i 0) last;
      refused 43 (fun () -> run more);
      let none = run (find [ ("batchSize", i 0) ]) in
      check "none at first" (batch none = [] && not (Bson.equal (cursor none) (i 0)));
      is "killed" "cursorsKilled" (l [ cursor none ]) (run [ ("killCursors", s "c"); ("cursors", l [ cursor none; Int64 5L ]) ]);
      refused 43 (fun () -> run [ ("getMore", cursor none); ("collection", s "c") ]);
      let goes_on what expected command = check_eq what ~show:string_of_bool ~expected ~got:(not (Bson.equal (cursor (run command)) (i 0))) in
      let few more = find (("filter", d [ ("n", i 3) ]) :: more) and aggregate stages = [ ("aggregate", s "c"); ("pipeline", l stages); ("cursor", d [ ("batchSize", i 10) ]) ] in
      let group = d [ ("$group", d [ ("_id", s "$n") ]) ] in
      goes_on "a full batch does not say that it is the last" true (few [ ("batchSize", i 25) ]);
      goes_on "but one that is not full" false (few [ ("batchSize", i 26) ]);
      goes_on "or has all that were asked for" false (few [ ("batchSize", i 10); ("limit", i 10) ]);
      goes_on "or that one" false (find [ ("batchSize", i 1); ("filter", d [ ("_id", i 3) ]) ]);
      goes_on "what was computed is no different" true (aggregate [ group ]);
      goes_on "nor what was limited then" true (aggregate [ group; d [ ("$limit", i 10) ] ]);
      goes_on "unlike a list" false [ ("listIndexes", s "c"); ("cursor", d [ ("batchSize", i 1) ]) ];
      let fails = run (find [ ("batchSize", i 1); ("projection", d [ ("x", d [ ("$divide", l [ i 1; d [ ("$subtract", l [ i 5; s "$_id" ]) ] ]) ]) ]) ]) in
      let more = [ ("getMore", cursor fails); ("collection", s "c") ] in
      refused 13 (fun () -> run [ ("getMore", cursor fails); ("collection", s "other") ]);
      refused 2 (fun () -> run more);
      refused 43 (fun () -> run more);
      let some = run (find [ ("filter", d [ ("n", i 3) ]); ("sort", d [ ("_id", i (-1)) ]); ("skip", i 1); ("limit", i 2); ("projection", d [ ("_id", i 1) ]) ]) in
      check_eq "with all options" ~show:Bson.to_string ~expected:(l [ i 233; i 223 ]) ~got:(ids some);
      is "at once" "cursor.id" (i 0) (run (find [ ("batchSize", i 5); ("singleBatch", yes) ]));
      is "count" "n" (i 25) (run [ ("count", s "c"); ("query", d [ ("n", i 3) ]) ]);
      is "within limits" "n" (i 4) (run [ ("count", s "c"); ("query", d [ ("n", i 3) ]); ("skip", i 21); ("limit", i 10) ]);
      is "distinct" "values" (l (List.init 10 i)) (run [ ("distinct", s "c"); ("key", s "n") ]);
      check "nowhere" (batch (run (find ~from:"none" [])) = [] && batch (Client.run (server.connect ()) ~db:"none" (find [])) = []);
      check_eq "and asking made nothing" ~show:(String.concat " ") ~expected:[ "t" ] ~got:(Burrow.Databases.names server.databases);
      refused 14 (fun () -> run (find [ ("filter", i 5) ]));
      refused 73 (fun () -> Client.run (server.connect ()) ~db:"../up" (find []));
      refused 59 (fun () -> run [ ("nonsense", i 1) ]))

let%test_unit "a cursor that stays open at the end of a capped collection" =
  with_client (fun _ run ->
      ignore (run [ ("create", s "c"); ("capped", yes); ("size", i 100_000) ]);
      ignore (run (insert (numbered 3)));
      let open_ more = run ([ ("find", s "c"); ("tailable", yes) ] @ more) in
      let first = open_ [ ("filter", d [ ("_id", d [ ("$gt", i 0) ]) ]); ("awaitData", yes) ] in
      let more ms = run [ ("getMore", cursor first); ("collection", s "c"); ("maxTimeMS", i ms) ] in
      is "what is there" "cursor.firstBatch.1._id" (i 2) first;
      is "nothing new" "cursor.nextBatch" (l []) (more 1);
      ignore (run (insert [ d [ ("_id", i 9) ] ]));
      let news = more 10_000 in
      is "what came" "cursor.nextBatch.0._id" (i 9) news;
      is "and it goes on" "cursor.id" (cursor first) news;
      is "as they lie, whatever index it is given" "cursor.firstBatch.0._id" (i 0) (open_ [ ("hint", s "_id_"); ("min", d [ ("_id", i 2) ]) ]);
      refused 2 (fun () -> open_ [ ("sort", d [ ("_id", i 1) ]) ]))

let%test_unit "large documents come in several replies" =
  with_client (fun _ run ->
      let large n = d [ ("_id", i n); ("x", s (String.make 7_000_000 'x')) ] in
      List.iter (fun n -> ignore (run (insert [ large n ]))) [ 0; 1; 2; 3; 4 ];
      let rec all from = match cursor from with (Int 0 | Int64 0L) -> [ ids from ] | id -> ids from :: all (run [ ("getMore", id); ("collection", s "c") ]) in
      let two = [ l [ i 0; i 1 ]; l [ i 2; i 3 ]; l [ i 4 ] ] in
      let show l = String.concat " " (List.map Bson.to_string l) in
      check_eq "found" ~show ~expected:two ~got:(List.filter (( <> ) (l [])) (all (run (find []))));
      check_eq "computed" ~show ~expected:two ~got:(all (run [ ("aggregate", s "c"); ("pipeline", l [ d [ ("$sort", d [ ("_id", i 1) ]) ] ]); ("cursor", d []) ])))

let%test_unit "pipelines" =
  with_client (fun _ run ->
      ignore (run (insert (numbered 30)));
      let aggregate ?(from = s "c") ?(more = []) stages = run ([ ("aggregate", from); ("pipeline", l (List.map d stages)); ("cursor", d more) ]) in
      let grouped = aggregate ~more:[ ("batchSize", i 4) ] [ [ ("$group", d [ ("_id", s "$n"); ("k", d [ ("$sum", i 1) ]) ]) ]; [ ("$sort", d [ ("_id", i 1) ]) ] ] in
      is "the first" "cursor.firstBatch.0" (d [ ("_id", i 0); ("k", i 3) ]) grouped;
      check_eq "the rest" ~show:Bson.to_string ~expected:(l (List.init 6 (fun n -> i (n + 4)))) ~got:(ids (run [ ("getMore", cursor grouped); ("collection", s "c") ]));
      check "into another" (batch (aggregate [ [ ("$out", d [ ("db", s "t"); ("coll", s "copy") ]) ] ]) = []);
      is "which is there" "n" (i 30) (run [ ("count", s "copy") ]);
      is "from nothing" "cursor.firstBatch.0.x" (i 2) (aggregate ~from:(i 1) [ [ ("$documents", l [ d [ ("x", i 1) ]; d [ ("x", i 2) ] ]) ]; [ ("$match", d [ ("x", i 2) ]) ] ]);
      let made n = [ ("$documents", l (List.init n (fun k -> d [ ("_id", i k) ]))) ] in
      check "from nothing into a collection" (batch (aggregate ~from:(i 1) [ made 3; [ ("$merge", s "made") ] ]) = []);
      is "which has them" "n" (i 3) (run [ ("count", s "made") ]);
      check "in the place of others" (batch (aggregate ~from:(i 1) [ made 2; [ ("$out", s "made") ] ]) = []);
      is "which are gone" "n" (i 2) (run [ ("count", s "made") ]);
      let with_variable = [ ("$merge", d [ ("into", s "made"); ("whenMatched", l [ d [ ("$set", d [ ("x", s "$$v") ]) ] ]) ]) ] in
      ignore (run [ ("aggregate", s "c"); ("pipeline", l [ d with_variable ]); ("cursor", d []); ("let", d [ ("v", i 7) ]) ]);
      is "with a variable of the command" "cursor.firstBatch.0.x" (i 7) (run [ ("find", s "made"); ("filter", d [ ("_id", i 1) ]) ]);
      check "nothing" (batch (aggregate [ [ ("$match", d [ ("_id", s "none") ]) ]; [ ("$out", s "empty") ] ]) = []);
      is "leaves an empty collection" "cursor.firstBatch.0.name" (s "empty") (run [ ("listCollections", i 1); ("filter", d [ ("name", s "empty") ]) ]);
      is "of a collection that is not there" "cursor.firstBatch" (l []) (aggregate ~from:(s "none") [ [ ("$match", d []) ] ]);
      is "counted there" "cursor.firstBatch" (l []) (aggregate ~from:(s "none") [ [ ("$count", s "n") ] ]);
      is "its size" "cursor.firstBatch.0.storageStats.count" (i 30) (aggregate [ [ ("$collStats", d [ ("storageStats", d []) ]) ] ]);
      is "its indexes" "cursor.firstBatch.0.name" (s "_id_") (aggregate [ [ ("$indexStats", d []) ] ]);
      refused 26 (fun () -> aggregate ~from:(s "none") [ [ ("$collStats", d [ ("count", d []) ]) ] ]))

let%test_unit "a pipeline that writes into another database" =
  with_client (fun server run ->
      ignore (run (insert (numbered 3)));
      let there = Client.run (server.connect ()) ~db:"other" in
      let into name = d [ ("coll", s name); ("db", s "other") ] in
      let aggregate from stages = ignore (run [ ("aggregate", from); ("pipeline", l (List.map d stages)); ("cursor", d []) ]) in
      let own = [ ("$lookup", d [ ("from", s "c"); ("localField", s "_id"); ("foreignField", s "_id"); ("as", s "own") ]) ] in
      aggregate (s "c") [ own; [ ("$out", into "a") ] ];
      is "with what its own database has" "cursor.firstBatch.2.own.0._id" (i 2) (there [ ("find", s "a") ]);
      aggregate (i 1) [ [ ("$documents", l [ d [ ("_id", i 1) ] ]) ]; own; [ ("$merge", d [ ("into", into "b") ]) ] ];
      is "from no collection" "cursor.firstBatch.0.own.0._id" (i 1) (there [ ("find", s "b") ]);
      ignore (run (insert ~into:"many" (numbered 2500)));
      aggregate (s "many") [ [ ("$match", d [ ("_id", d [ ("$gte", i 100) ]) ]) ]; [ ("$out", into "many") ] ];
      is "in several parts" "n" (i 2400) (there [ ("count", s "many") ]);
      refused 31321 (fun () -> aggregate (s "c") [ [ ("$out", d [ ("db", s "admin"); ("coll", s "a") ]) ] ]);
      refused 31320 (fun () -> aggregate (s "c") [ [ ("$merge", d [ ("into", d [ ("db", s "local"); ("coll", s "a") ]) ]) ] ]);
      refused 73 (fun () -> aggregate (s "c") [ [ ("$out", d [ ("db", s "a.b"); ("coll", s "a") ]) ] ]))

let%test_unit "a pipeline that makes a time series" =
  with_client (fun _ run ->
      let measured n = d [ ("_id", i n); ("at", Bson.Date (Int64.of_int (n * 1000))); ("of", s "door") ] in
      ignore (run (insert (List.init 3 measured)));
      let aggregate stages = ignore (run [ ("aggregate", s "c"); ("pipeline", l (List.map d stages)); ("cursor", d []) ]) in
      let into ?(name = "series") how = [ ("$out", d [ ("db", s "t"); ("coll", s name); ("timeseries", d how) ]) ] in
      let of_doors = [ ("timeField", s "at"); ("metaField", s "of") ] in
      aggregate [ into of_doors ];
      let made = run [ ("listCollections", i 1); ("filter", d [ ("name", s "series") ]) ] in
      is "is made" "cursor.firstBatch.0.type" (s "timeseries") made;
      is "as it is said" "cursor.firstBatch.0.options.timeseries.metaField" (s "of") made;
      aggregate [ [ ("$limit", i 2) ]; into (of_doors @ [ ("granularity", s "seconds") ]) ];
      is "or is one already" "n" (i 2) (run [ ("count", s "series") ]);
      let refused code stages = refused code (fun () -> aggregate stages) in
      refused 7406103 [ into [ ("timeField", s "at") ] ];
      refused 7268700 [ into ~name:"c" of_doors ];
      refused 2 [ into ~name:"timeless" [ ("timeField", s "of") ] ];
      refused 40414 [ into ~name:"timeless" [] ];
      refused 1074330 [ [ ("$merge", s "series") ] ];
      is "and nothing is left of what was refused" "cursor.firstBatch" (l []) (run [ ("listCollections", i 1); ("filter", d [ ("name", s "timeless") ]) ]))

(* All answers are those of a mongod 8.3. *)
let%test_unit "what an index has of a document, instead of the document" =
  with_client (fun _ run ->
      ignore
        (run
           (insert
              [ d [ ("_id", i 1); ("a", i 3); ("b", l [ i 1; i 2 ]); ("s", s "x") ]; d [ ("_id", i 2); ("a", i 1); ("b", i 5) ]; d [ ("_id", i 3); ("b", i 7) ];
                d [ ("_id", i 4); ("a", l [ i 4; i 5 ]); ("c", d [ ("d", i 1) ]) ] ]));
      let gives expected ?(more = []) filter =
        let got = batch (run ([ ("find", s "c"); ("filter", d filter); ("returnKey", yes) ] @ more)) in
        check_eq (Bson.to_string (d (filter @ more))) ~expected ~got:(String.concat " " (List.map Bson.to_string got))
      in
      let from n = d [ ("$gte", i n) ] and sort name = ("sort", d [ (name, i 1) ]) in
      gives "{} {} {}" [ ("a", from 0) ];
      gives "{_id: 2}" [ ("_id", i 2) ];
      gives "{_id: 3} {_id: 4}" [ ("_id", from 3) ];
      gives "{_id: 1} {_id: 2} {_id: 3} {_id: 4}" [] ~more:[ sort "_id" ];
      gives "{} {} {} {}" [] ~more:[ ("sort", d [ ("_id", i 1); ("b", i 1) ]) ];
      let index name key = d [ ("key", d key); ("name", s name) ] in
      let indexes = [ index "a" [ ("a", i 1) ]; index "ba" [ ("b", i (-1)); ("a", i 1) ]; index "cd" [ ("c.d", i 1) ] ] in
      ignore (run [ ("createIndexes", s "c"); ("indexes", l indexes) ]);
      gives "{a: 1}" [ ("a", i 1) ];
      gives "{a: null}" [ ("a", Bson.Null) ];
      gives "{a: 1} {a: 3} {a: 4}" [ ("a", from 0) ];
      gives "{a: 4}" [ ("a", from 4) ] ~more:[ ("sort", d [ ("a", i (-1)) ]) ];
      gives "{a: 5} {a: 3} {a: 1} {a: null}" [] ~more:[ ("sort", d [ ("a", i (-1)) ]) ];
      gives "{a: null} {a: 1} {a: 3} {a: 4}" [] ~more:[ sort "a" ];
      gives "{a: 1}" [] ~more:[ sort "a"; ("skip", i 1); ("limit", i 1) ];
      gives "{b: 7, a: null} {b: 5, a: 1} {b: 2, a: 3}" [ ("b", from 1) ];
      gives "{a: 1} {a: 4} {a: 3}" [ ("a", from 0) ] ~more:[ sort "s" ];
      gives "{a: 1} {b: 7, a: null}" [ ("$or", l [ d [ ("a", i 1) ]; d [ ("b", i 7) ] ]) ];
      gives "{c.d: 1}" [ ("c.d", i 1) ] ~more:[ ("projection", d [ ("a", i 1) ]) ];
      gives "{} {} {} {}" [];
      gives "{} {} {}" [ ("a", from 0) ] ~more:[ ("hint", d [ ("$natural", i 1) ]) ];
      (* the _id is no value of theirs, whatever is asked of it *)
      gives "{a: 1} {a: 4}" [ ("a", from 0); ("_id", d [ ("$ne", i 1) ]) ] ~more:[ ("hint", s "a") ];
      gives "{b: 7, a: null}" [ ("b", i 7); ("_id", d [ ("$gt", i 2) ]) ] ~more:[ ("hint", s "ba") ];
      let between low high = [ ("min", d [ ("a", low) ]); ("max", d [ ("a", high) ]); ("hint", s "a") ] in
      gives "{a: 3} {a: 4}" [ ("_id", d [ ("$in", l [ i 1; i 4 ]) ]) ] ~more:(between (i 1) (i 6));
      gives "{a: null} {a: 1}" [ ("_id", d [ ("$gt", i 1); ("$lt", i 4) ]) ] ~more:(between Bson.Null (i 3));
      refused 51176 (fun () -> run ([ ("find", s "c"); ("min", d [ ("a", i 1); ("_id", i 1) ]); ("max", d [ ("a", i 6) ]); ("hint", s "a") ]));
      refused 51174 (fun () -> run ([ ("find", s "c"); ("min", d [ ("a", i 1); ("_id", i 1) ]); ("hint", s "a") ]));
      let first = run [ ("find", s "c"); ("filter", d [ ("a", from 0) ]); ("returnKey", yes); ("batchSize", i 1) ] in
      let next = run [ ("getMore", cursor first); ("collection", s "c") ] in
      check_eq "in parts" ~expected:"[{a: 3}, {a: 4}]" ~got:(Bson.to_string (get "cursor.nextBatch" next));
      ignore (run (insert [ d [ ("_id", i 5); ("a", l [ i 2; i 9 ]); ("b", i 3) ] ]));
      gives "{b: 3, a: 9}" [ ("b", from 2); ("a", from 8) ] ~more:[ ("hint", s "ba") ];
      gives "{b: 3, a: 2}" [ ("a", from 8) ] ~more:[ ("hint", s "ba") ];
      (* from the end only if the index gives the order *)
      ignore (run (insert [ d [ ("_id", i 6); ("a", l [ i 20; i 25 ]); ("b", i 1) ] ]));
      gives "{b: 1, a: 20}" [ ("_id", i 6) ] ~more:[ ("hint", s "ba"); ("sort", d [ ("a", i (-1)) ]) ];
      ignore (run [ ("create", s "series"); ("timeseries", d [ ("timeField", s "at") ]) ]);
      refused 168 (fun () -> run [ ("find", s "series"); ("returnKey", yes) ]);
      refused 72 (fun () -> run [ ("find", s "c"); ("returnKey", yes); ("projection", d [ ("k", d [ ("$meta", s "sortKey") ]) ]) ]))

let%test_unit "what is said of a storage engine is given back" =
  with_client (fun server run ->
      let storage text = ("storageEngine", d [ ("wiredTiger", d [ ("configString", s text) ]) ]) in
      let create more = run (("create", s "x") :: more) in
      let given_back name =
        let list = run [ ("listCollections", i 1); ("filter", d [ ("name", s name) ]) ] in
        is "as it was said" "cursor.firstBatch.0.options" (d [ storage "a" ]) list
      in
      ignore (create [ storage "a" ]);
      given_back "x";
      is "the same again" "ok" (i 1) (create [ storage "a" ]);
      refused 48 (fun () -> create [ storage "b" ]);
      refused 48 (fun () -> create []);
      ignore (Client.run (server.connect ()) ~db:"admin" [ ("renameCollection", s "t.x"); ("to", s "t.y") ]);
      given_back "y")

let%test_unit "collections and indexes" =
  with_client (fun server run ->
      ignore (run (insert (numbered 30)));
      let made = run [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("n", i 1) ]); ("name", s "n_1") ]; d [ ("key", d [ ("m", i 1) ]); ("name", s "m"); ("sparse", yes); ("unique", yes) ] ]) ] in
      is "before" "numIndexesBefore" (i 1) made;
      is "after" "numIndexesAfter" (i 3) made;
      let listed = batch (run [ ("listIndexes", s "c") ]) in
      check_eq "listed as declared" ~show:Bson.to_string
        ~expected:(d [ ("v", i 2); ("key", d [ ("m", i 1) ]); ("name", s "m"); ("unique", yes); ("sparse", yes) ])
        ~got:(List.nth listed 2);
      is "expires" "ok" (i 1) (run [ ("collMod", s "c"); ("index", d [ ("name", s "n_1"); ("expireAfterSeconds", i 60) ]) ]);
      is "after a minute" "cursor.firstBatch.1.expireAfterSeconds" (i 60) (run [ ("listIndexes", s "c") ]);
      is "dropped" "nIndexesWas" (i 3) (run [ ("dropIndexes", s "c"); ("index", d [ ("n", i 1) ]) ]);
      is "gone already" "nIndexesWas" (i 2) (run [ ("dropIndexes", s "c"); ("index", d [ ("n", i 1) ]) ]);
      ignore (run [ ("dropIndexes", s "c"); ("index", s "*") ]);
      check_eq "but for one" ~show:string_of_int ~expected:1 ~got:(List.length (batch (run [ ("listIndexes", s "c") ])));
      let sound = run [ ("validate", s "c"); ("whatever", yes) ] in
      is "is sound" "valid" yes sound;
      is "all of it" "nrecords" (i 30) sound;
      is "with its index" "keysPerIndex" (d [ ("_id_", i 30) ]) sound;
      refused 72 (fun () -> run [ ("validate", s "c"); ("full", yes); ("background", yes) ]);
      let validator = d [ ("n", d [ ("$type", s "int") ]) ] in
      ignore (run [ ("create", s "strict"); ("validator", validator) ]);
      ignore (run [ ("create", s "strict"); ("validator", validator) ]);
      refused 48 (fun () -> run [ ("create", s "strict") ]);
      refused 72 (fun () -> run [ ("create", s "x"); ("capped", yes) ]);
      is "takes no other" "writeErrors.0.code" (i 121) (run (insert ~into:"strict" [ d [ ("n", s "a") ] ]));
      let names more = List.map (get "name") (batch (run (("listCollections", i 1) :: more))) in
      check "listed" (names [] = [ s "c"; s "strict" ] && names [ ("filter", d [ ("name", s "c") ]) ] = [ s "c" ]);
      is "with its validator" "cursor.firstBatch.1.options.validator" validator (run [ ("listCollections", i 1) ]);
      ignore (run [ ("collMod", s "strict"); ("validator", d []) ]);
      is "no more" "n" (i 1) (run (insert ~into:"strict" [ d [ ("n", s "a") ] ]));
      is "stats" "collections" (i 2) (run [ ("dbStats", i 1) ]);
      is "of one" "count" (i 30) (run [ ("collStats", s "c") ]);
      let admin = Client.run (server.connect ()) ~db:"admin" in
      ignore (admin [ ("renameCollection", s "t.c"); ("to", s "t.d") ]);
      is "renamed" "n" (i 30) (run [ ("count", s "d") ]);
      ignore (run [ ("drop", s "d") ]);
      check "dropped" (names [] = [ s "strict" ]);
      ignore (run [ ("create", s "log"); ("capped", yes); ("size", i 4096); ("max", i 5) ]);
      let stats = run [ ("collStats", s "log"); ("scale", i 1024) ] in
      is "is capped" "capped" yes stats;
      is "at so many bytes" "maxSize" (i 4) stats;
      is "at so many documents" "max" (i 5) stats;
      ignore (run [ ("drop", s "log") ]);
      ignore (run [ ("create", s "measured"); ("timeseries", d [ ("timeField", s "at"); ("metaField", s "of") ]) ]);
      is "a time series, which has no name of its own" "cursor.firstBatch.0.info" (d [ ("readOnly", no) ]) (run [ ("listCollections", i 1); ("filter", d [ ("type", s "timeseries") ]) ]);
      is "has one index" "nIndexesWas" (i 1) (run [ ("drop", s "measured") ]);
      is "databases" "databases.0.name" (s "t") (admin [ ("listDatabases", i 1) ]);
      ignore (run [ ("dropDatabase", i 1) ]);
      is "gone" "databases" (l []) (admin [ ("listDatabases", i 1) ]))

(* bypassEmptyTsReplacement is what mongorestore says *)
let%test_unit "indexes with the same keys are told apart by their names" =
  with_client (fun _ run ->
      let index ?(more = []) name = d ([ ("key", d [ ("k", i 1) ]); ("name", s name) ] @ more) in
      ignore (run [ ("createIndexes", s "c"); ("indexes", l [ index "all"; index "some" ~more:[ ("partialFilterExpression", d [ ("n", i 1) ]) ] ]) ]);
      let left () = List.map (get "name") (batch (run [ ("listIndexes", s "c") ])) and drop index = run [ ("dropIndexes", s "c"); ("index", index) ] in
      let k = d [ ("k", i 1) ] in
      refused 181 (fun () -> drop k);
      refused 181 (fun () -> run [ ("collMod", s "c"); ("index", d [ ("keyPattern", k); ("hidden", yes) ]) ]);
      refused 27 (fun () -> run (find [ ("hint", k) ]));
      check "none is gone" (left () = [ s "_id_"; s "all"; s "some" ]);
      ignore (run (find [ ("hint", s "some") ]));
      ignore (drop (l [ s "some" ]));
      ignore (run (find [ ("hint", k) ]));
      ignore (drop (l [ s "*" ]));
      check "a star in a list is all" (left () = [ s "_id_" ]))

let%test_unit "an empty timestamp is the time of now" =
  with_client (fun _ run ->
      let empty = Bson.Timestamp { t = 0; i = 0 } in
      let found what expected =
        is what "cursor.firstBatch.0.at" expected (run [ ("find", s "a"); ("projection", d [ ("at", d [ ("$cond", l [ d [ ("$eq", l [ s "$at"; empty ]) ]; empty; Null ]) ]) ]) ])
      in
      let insert more = ignore (run ([ ("insert", s "a"); ("documents", l [ d [ ("_id", i 1); ("at", empty) ] ]) ] @ more)) in
      let replace more = ignore (run ([ ("update", s "a"); ("updates", l [ d [ ("q", d []); ("u", d [ ("at", empty) ]) ] ]) ] @ more)) in
      let as_it_is = [ ("bypassEmptyTsReplacement", yes) ] in
      insert [];
      found "in a new document" Null;
      replace as_it_is;
      found "not if the command says so" empty;
      replace [];
      found "in one that takes the place of another" Null;
      ignore (run [ ("drop", s "a") ]);
      insert as_it_is;
      found "nor in a new one" empty)

let%test_unit "what tools ask of a server" =
  with_client (fun server run ->
      let admin = Client.run (server.connect ()) ~db:"admin" in
      let top () = admin [ ("top", i 1) ] in
      is "nothing is counted before" "totals.t.a" Null (top ());
      ignore (run [ ("insert", s "a"); ("documents", l [ d [] ]) ]);
      ignore (run [ ("find", s "a") ]);
      ignore (run [ ("ping", i 1) ]);
      let of_a = match top () with Document [ ("totals", Document totals); _ ] -> List.assoc "t.a" totals | other -> other in
      is "all of a collection" "total.count" (i 2) of_a;
      is "what it did" "insert.count" (i 1) of_a;
      is "and took from it" "readLock.count" (i 1) of_a;
      refused 26 (fun () -> run [ ("listIndexes", s "none") ]);
      let status = admin [ ("serverStatus", i 1) ] in
      is "was refused" "asserts.user" (i 1) status;
      check "messages are counted" (match get "network.numRequests" status with Int64 n -> n >= 6L | _ -> false);
      check "memory" (match get "mem.resident" status with Int n -> n > 0 | _ -> false);
      let commands = admin [ ("listCommands", i 1) ] in
      is "who may write" "commands.setFeatureCompatibilityVersion.adminOnly" yes commands;
      is "without a login" "commands.ping.requiresAuth" (Bool false) commands;
      refused 7369100 (fun () -> admin [ ("setFeatureCompatibilityVersion", s Status.compatibility) ]);
      refused 4926900 (fun () -> admin [ ("setFeatureCompatibilityVersion", s "9.0"); ("confirm", yes) ]))
(* what mongod 8.3.3 says of the same chunks *)
let%test_unit "the hash of a file in GridFS" =
  with_client (fun _ run ->
      let id = Bson.Object_id "6754ed8e584bc9ceaae3c072" in
      let binary data = Bson.Binary { subtype = 0; data } in
      let chunk ?(data = binary "hello") n = [ ("n", n); ("data", data) ] in
      let store file chunks = ignore (run (insert ~into:"fs.chunks" (List.map (fun chunk -> d (("files_id", file) :: chunk)) chunks))) in
      let hash ?(more = []) file = run (("filemd5", file) :: more) in
      is "a file that is not there" "numChunks" (i 0) (hash id);
      is "has the hash of nothing" "md5" (s "d41d8cd98f00b204e9800998ecf8427e") (hash id);
      store id [ chunk (Bson.Int64 1L) ~data:(binary " world"); chunk (i 0) ];
      refused 291 (fun () -> hash id);
      ignore (run [ ("createIndexes", s "fs.chunks"); ("indexes", l [ d [ ("key", d [ ("files_id", i 1); ("n", i 1) ]); ("name", s "chunks") ] ]) ]);
      is "in the order of its chunks" "md5" (s "5eb63bbbe01eeed093cb22bb8f5acdc3") (hash id);
      is "of two" "numChunks" (i 2) (hash id ~more:[ ("root", s "") ]);
      is "of another bucket" "numChunks" (i 0) (hash id ~more:[ ("root", s "photos") ]);
      let broken = [ (10040, chunk (i 1)); (10040, chunk (Float 0.5)); (50849, chunk (i 0) ~data:(s "hello")); (50848, [ ("n", i 0) ]) ] in
      List.iteri (fun file (code, chunk) -> store (i file) [ chunk ]; refused code (fun () -> hash (i file))) broken;
      refused 73 (fun () -> hash id ~more:[ ("root", i 1) ]);
      ignore (run [ ("create", s "view.chunks"); ("viewOn", s "fs.chunks"); ("pipeline", l []) ]);
      refused 166 (fun () -> hash id ~more:[ ("root", s "view") ]))

let%test_unit "a client that wants only what is stable" =
  with_client (fun server run ->
      let strict = [ ("apiVersion", s "1"); ("apiStrict", yes) ] in
      ignore (run (insert (numbered 3) @ strict));
      let aggregate stages = run ([ ("aggregate", s "c"); ("pipeline", l (List.map d stages)); ("cursor", d []) ] @ strict) in
      is "what is" "cursor.firstBatch.0.n" (i 3) (aggregate [ [ ("$collStats", d [ ("count", d []) ]) ]; [ ("$project", d [ ("n", s "$count") ]) ] ]);
      List.iter (fun command -> refused 323 (fun () -> run (command @ strict)))
        [ [ ("distinct", s "c"); ("key", s "n") ]; [ ("isMaster", i 1) ]; [ ("findandmodify", s "c"); ("remove", yes) ]; find [ ("tailable", Bool false) ];
          [ ("update", s "c"); ("updates", l [ d [ ("q", d []); ("u", d [ ("$set", d [ ("a", i 1) ]) ]); ("sort", d [ ("n", i 1) ]) ] ]) ] ];
      List.iter (fun stage -> refused 323 (fun () -> aggregate [ stage ]))
        [ [ ("$indexStats", d []) ]; [ ("$collStats", d [ ("storageStats", d []) ]) ]; [ ("$facet", d [ ("a", l [ d [ ("$indexStats", d []) ] ]) ]) ];
          [ ("$changeStream", d [ ("showExpandedEvents", yes) ]) ] ];
      let fresh = d [ ("$createObjectId", d []) ] and score = d [ ("$meta", s "textScore") ] in
      List.iter (fun command -> refused 323 (fun () -> run (command @ strict)))
        [ find [ ("filter", d [ ("$expr", fresh) ]) ]; find [ ("projection", d [ ("a", fresh) ]) ]; find [ ("sort", d [ ("a", score) ]) ];
          [ ("update", s "c"); ("updates", l [ d [ ("q", d []); ("u", l [ d [ ("$set", d [ ("a", fresh) ]) ] ]) ] ]) ];
          [ ("explain", d (find [ ("projection", d [ ("a", fresh) ]) ])) ]; [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("a", s "text") ]); ("name", s "a") ] ]) ] ];
      let foremost = d [ ("$top", d [ ("output", s "$n"); ("sortBy", d [ ("n", i 1) ]) ]) ] in
      is "one of many is, one of a list is not" "cursor.firstBatch.0.n" (i 0) (aggregate [ [ ("$group", d [ ("_id", Null); ("n", foremost) ]) ] ]);
      check "what is only written down" (List.length (batch (aggregate [ [ ("$project", d [ ("a", d [ ("$literal", fresh) ]) ]) ] ])) = 3);
      ignore (run ([ ("update", s "c"); ("updates", l [ d [ ("q", d [ ("n", i 9) ]); ("u", d [ ("$currentDate", d [ ("a", yes) ]) ]) ] ]) ] @ strict));
      let more = [ ("getMore", cursor (run (find (("batchSize", i 1) :: strict)))); ("collection", s "c") ] in
      refused 347 (fun () -> run more);
      check "a cursor goes on for who says the same" (List.length (batch (run (more @ strict))) = 2);
      let admin = Client.run (server.connect ()) ~db:"admin" in
      ignore (admin [ ("setParameter", i 1); ("requireApiVersion", yes) ]);
      refused 498870 (fun () -> run [ ("ping", i 1) ]);
      ignore (run (("ping", i 1) :: strict)))

let%test_unit "read only" =
  with_server ~read_only:true (fun server ->
      let run = Client.run (server.connect ()) ~db:"t" in
      let e = Burrow.Databases.get server.databases "t" in
      ignore (Burrow.Engine.insert e (Burrow.Engine.collection e "c") (d []));
      is "reads" "n" (i 1) (run [ ("count", s "c") ]);
      List.iter (fun command -> refused 13 (fun () -> run command))
        [ insert []; [ ("drop", s "c") ]; [ ("aggregate", s "c"); ("pipeline", l [ d [ ("$out", s "x") ] ]) ] ])

let%test_unit "a write concern that cannot be had is told of, also with an error" =
  with_server ~replica_set:(Burrow_server.replica_set "rs") (fun server ->
      let ask command = Client.ask (server.connect ()) ~db:"t" (command @ [ ("writeConcern", d [ ("w", i 2) ]) ]) in
      let done_ = ask (insert (numbered 1)) in
      is "done" "n" (i 1) done_;
      is "by one" "writeConcernError.code" (i 100) done_;
      let refused = ask [ ("dropIndexes", s "nothing"); ("index", s "x_1") ] in
      is "refused" "code" (i 26) refused;
      is "by one" "writeConcernError.code" (i 100) refused)

let%test_unit "a client that sends nonsense harms itself alone" =
  with_server ~max_message_bytes:1000 (fun server ->
      let one = server.connect () and other = server.connect () in
      check "too large" (Option.is_some (raised (fun () -> Client.run one ~db:"t" [ ("ping", s (String.make 2000 'x')) ])));
      ignore (Client.run other ~db:"t" [ ("ping", i 1) ]);
      check "is told of" (List.exists (fun (e : Event.t) -> match e.what with Broken _ -> true | _ -> false) !(server.events)))

let%test_unit "a long query does not hold up the program" =
  with_client (fun server run ->
      let e = Burrow.Databases.get server.databases "t" in
      let c = Burrow.Engine.collection e "c" in
      ignore (Burrow.Engine.insert_many e c (List.init 10_000 (fun n -> d [ ("_id", i n) ])));
      let sum = d [ ("input", d [ ("$range", l [ i 0; i 200 ]) ]); ("initialValue", i 0); ("in", d [ ("$add", l [ s "$$value"; s "$$this" ]) ]) ] in
      let slow = d [ ("$expr", d [ ("$lt", l [ d [ ("$reduce", sum) ]; i 0 ]) ]) ] in
      let over = ref false and turns = ref 0 in
      Eio.Fiber.both
        (fun () -> ignore (run [ ("count", s "c"); ("query", slow) ]); over := true)
        (fun () -> while not !over do Eio.Time.sleep (Eio.Stdenv.clock server.env) 0.001; incr turns done);
      check (Printf.sprintf "it had only %d turns" !turns) (!turns > 10))
