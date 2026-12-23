(* What a server tells of the work that it has done: in system.profile, in $indexStats and as an event. *)
open Support

let ok what answer = is what "ok" (Bson.float 1.) answer
let find ?(more = []) selector = [ ("find", s "c"); ("filter", d selector) ] @ more
let recorded run selector = batch (run [ ("find", s "system.profile"); ("filter", d selector) ])
let last run selector = match List.rev (recorded run selector) with document :: _ -> document | [] -> Bson.Null

let hundred run =
  ok "a hundred" (run [ ("insert", s "c"); ("documents", l (List.init 100 (fun n -> d [ ("_id", i n); ("a", i (n / 10)); ("b", i n) ]))) ]);
  ok "an index" (run [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("a", i 1) ]); ("name", s "a_1") ] ]) ])

let%test_unit "what is done in a database is in its system.profile, as MongoDB has it there" =
  with_client @@ fun _ run ->
  hundred run;
  let before = run [ ("profile", i 2) ] in
  List.iter (fun (path, v) -> is "what it was" path v before) [ ("was", i 0); ("slowms", i 10_000); ("sampleRate", Bson.float 1.) ];
  ignore (run (find [ ("a", i 3); ("b", i 35) ]));
  let query = last run [ ("op", s "query"); ("ns", s "t.c") ] in
  List.iter
    (fun (path, v) -> is "a find" path v query)
    [ ("command.find", s "c"); ("command.filter.a", i 3); ("command.$db", s "t"); ("keysExamined", i 10); ("docsExamined", i 10); ("nreturned", i 1);
      ("planSummary", s "IXSCAN { a: 1 }"); ("cursorExhausted", yes); ("execStats.stage", s "FETCH"); ("execStats.inputStage.indexName", s "a_1"); ("user", s "") ];
  check "nobody gave it an _id" (get "_id" query = Bson.Null);
  let is_whole = List.for_all (fun name -> get name query <> Bson.Null) [ "opid"; "millis"; "ts"; "client"; "responseLength"; "protocol"; "numYield" ] in
  check "and all that programs look for" is_whole;
  ignore (run (find [ ("nope", i 1) ]));
  is "a scan" "planSummary" (s "COLLSCAN") (last run [ ("op", s "query"); ("command.filter.nope", i 1) ]);
  ok "off again" (run [ ("profile", i 0) ]);
  let n = List.length (recorded run []) in
  ignore (run (find []));
  check_eq "and then nothing more" ~show:string_of_int ~expected:n ~got:(List.length (recorded run []))

let%test_unit "a profiler records each statement of a command, and what a getMore goes on with" =
  with_client @@ fun _ run ->
  hundred run;
  ok "on" (run [ ("profile", i 2) ]);
  let update id n = d [ ("q", d [ ("_id", i id) ]); ("u", d [ ("$set", d [ ("a", i n) ]) ]) ] in
  ok "two updates" (run [ ("update", s "c"); ("updates", l [ update 1 77; update 2 0 ]) ]);
  (match recorded run [ ("op", s "update") ] with
   | [ first; second ] ->
     List.iter (fun (path, v) -> is "the first" path v first)
       [ ("command.q._id", i 1); ("command.multi", no); ("nMatched", i 1); ("nModified", i 1); ("keysInserted", i 1); ("keysDeleted", i 1);
         ("planSummary", s "EXPRESS_IXSCAN { _id: 1 },EXPRESS_UPDATE") ];
     List.iter (fun (path, v) -> is "the second changes nothing" path v second) [ ("command.q._id", i 2); ("nMatched", i 1); ("nModified", i 0) ]
   | all -> fail (Printf.sprintf "%d documents and not two" (List.length all)));
  ok "deletes" (run [ ("delete", s "c"); ("deletes", l [ d [ ("q", d [ ("a", i 9) ]); ("limit", i 0) ] ]) ]);
  let gone = last run [ ("op", s "remove") ] in
  List.iter (fun (path, v) -> is "a delete" path v gone) [ ("ndeleted", i 10); ("keysDeleted", i 20); ("docsExamined", i 10) ];
  let first = run (find [] ~more:[ ("batchSize", i 2) ]) in
  ok "more" (run [ ("getMore", cursor first); ("collection", s "c") ]);
  let more = last run [ ("op", s "getmore") ] in
  List.iter (fun (path, v) -> is "a getMore" path v more) [ ("originatingCommand.find", s "c"); ("nreturned", i 88); ("planSummary", s "COLLSCAN") ];
  check "which has the same cursor" (Bson.equal (get "cursorid" more) (cursor first));
  ok "unique" (run [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("b", i 1) ]); ("name", s "b_1"); ("unique", yes) ] ]) ]);
  ignore (run [ ("update", s "c"); ("updates", l [ d [ ("q", d [ ("_id", i 1) ]); ("u", d [ ("$set", d [ ("b", i 5) ]) ]) ] ]) ]);
  let refused = last run [ ("op", s "update") ] in
  List.iter (fun (path, v) -> is "a clash" path v refused) [ ("ok", Bson.float 0.); ("errCode", i 11000); ("errName", s "DuplicateKey"); ("nMatched", Null) ]

let%test_unit "a statement is recorded as MongoDB writes it, whatever the order of its options was" =
  with_client @@ fun server run ->
  let admin = server.connect () in
  hundred run;
  ok "on" (run [ ("profile", i 2) ]);
  let ci = d [ ("locale", s "en"); ("strength", i 2) ] and set = d [ ("$set", d [ ("x", i 1) ]) ] and a = d [ ("a", i 9) ] in
  let by_a = d [ ("a", i 1) ] and by_name = d [ ("$hint", s "a_1") ] in
  let is_shown op fields = is op "command" (d fields) (last run [ ("op", s op) ]) in
  ok "an update" (run [ ("update", s "c"); ("updates", l [ d [ ("collation", ci); ("hint", s "a_1"); ("sort", by_a); ("u", set); ("q", a) ] ]) ]);
  is_shown "update" [ ("q", a); ("u", set); ("sort", by_a); ("hint", by_name); ("multi", no); ("upsert", no); ("collation", ci) ];
  ok "a delete" (run [ ("delete", s "c"); ("deletes", l [ d [ ("collation", ci); ("hint", by_a); ("limit", i 1); ("q", a) ] ]) ]);
  is_shown "remove" [ ("q", a); ("limit", i 1); ("hint", by_a); ("collation", ci) ];
  let bulk op = ok "in bulk" (Client.run admin ~db:"admin" [ ("bulkWrite", i 1); ("ops", l [ d op ]); ("nsInfo", l [ d [ ("ns", s "t.c") ] ]) ]) in
  bulk [ ("update", i 0); ("updateMods", set); ("collation", ci); ("filter", a) ];
  is_shown "bulkWrite" [ ("update", i 0); ("filter", a); ("multi", no); ("updateMods", set); ("upsert", no); ("collation", ci) ];
  bulk [ ("delete", i 0); ("hint", s "a_1"); ("collation", ci); ("filter", a) ];
  is_shown "bulkWrite" [ ("delete", i 0); ("filter", a); ("multi", no); ("hint", by_name); ("collation", ci) ]

let%test_unit "a profiler wants what is slow, or what its filter says, or a part of it" =
  with_client @@ fun _ run ->
  hundred run;
  let level ?(more = []) n = ok "a level" (run (("profile", i n) :: more)) in
  let asked n = ignore (run (find [ ("b", i n) ])); recorded run [ ("command.filter.b", i n) ] <> [] in
  level 1;
  check "nothing here takes ten seconds" (not (asked 1));
  level 1 ~more:[ ("slowms", i 0) ];
  check "everything takes some time" (asked 2);
  level 1 ~more:[ ("sampleRate", Bson.float 0.) ];
  check "none of a hundred" (not (asked 3));
  level 1 ~more:[ ("sampleRate", Bson.float 1.); ("filter", d [ ("op", s "query"); ("nreturned", d [ ("$gt", i 1) ]) ]) ];
  check "less than the filter wants" (not (asked 4));
  ignore (run (find [ ("a", i 4) ]));
  check "and as much as it does" (recorded run [ ("command.filter.a", i 4) ] <> []);
  let said = run [ ("profile", i (-1)) ] in
  is "how it is" "filter" (d [ ("$and", l [ d [ ("op", d [ ("$eq", s "query") ]) ]; d [ ("nreturned", d [ ("$gt", i 1) ]) ] ]) ]) said;
  is "how it is" "was" (i 1) said;
  level 0 ~more:[ ("filter", s "unset") ];
  is "without it" "filter" Null (run [ ("profile", i (-1)) ]);
  let error n command = refused n (fun () -> run command) in
  error 2 [ ("profile", i 1); ("sampleRate", Bson.float 1.5) ];
  error 2 [ ("profile", i 1); ("filter", d [ ("$nope", i 1) ]) ]

let%test_unit "system.profile is written by the server alone, and nobody hears of it in the log" =
  with_client ~log:Burrow.Oplog.usual @@ fun server run ->
  hundred run;
  ok "on" (run [ ("profile", i 2) ]);
  let error n command = refused n (fun () -> run command) in
  error 73 [ ("insert", s "system.profile"); ("documents", l [ d [] ]) ];
  error 73 [ ("delete", s "system.profile"); ("deletes", l [ d [ ("q", d []); ("limit", i 0) ] ]) ];
  error 20 [ ("drop", s "system.profile") ];
  let options = get "0" (l (batch (run [ ("listCollections", i 1); ("filter", d [ ("name", s "system.profile") ]) ]))) in
  is "capped" "options" (d [ ("capped", yes); ("size", i 1048576) ]) options;
  is "without an index" "idIndex" Null options;
  let e = Burrow.Databases.get server.databases "t" in
  let told, _ = Option.get (Burrow.Engine.oplog_read e ~after:0 1000) in
  check "not even that it was made" (told <> [] && List.for_all (fun (entry : Burrow.Oplog.entry) -> entry.ns <> "system.profile") told);
  ok "off" (run [ ("profile", i 0) ]);
  is "dropped" "nIndexesWas" (i 0) (run [ ("drop", s "system.profile") ])

let%test_unit "$indexStats says how often each index was used" =
  with_client @@ fun _ run ->
  hundred run;
  let ops () =
    let one stats = (Option.get (Bson.get_string stats "name"), get "accesses.ops" stats) in
    List.map one (batch (run [ ("aggregate", s "c"); ("pipeline", l [ d [ ("$indexStats", d []) ] ]); ("cursor", d []) ]))
  in
  let shown l = String.concat ", " (List.map (fun (name, n) -> name ^ " " ^ Bson.to_string n) l) in
  let are what expected = check_eq what ~show:shown ~expected:(List.map (fun (name, n) -> (name, Bson.Int64 (Int64.of_int n))) expected) ~got:(ops ()) in
  are "new" [ ("_id_", 0); ("a_1", 0) ];
  List.iter (fun command -> ok "used" (run command))
    [ find [ ("a", i 1) ]; find [ ("_id", i 1) ]; find [ ("b", i 1) ]; find []; [ ("count", s "c"); ("query", d [ ("a", i 1) ]) ];
      [ ("delete", s "c"); ("deletes", l [ d [ ("q", d [ ("a", i 1) ]); ("limit", i 0) ] ]) ]; [ ("explain", d (find [ ("a", i 1) ])) ] ];
  are "by three that looked for something in it" [ ("_id_", 1); ("a_1", 3) ];
  ok "gone" (run [ ("dropIndexes", s "c"); ("index", s "a_1") ]);
  ok "and there again" (run [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("a", i 1) ]); ("name", s "a_1") ] ]) ]);
  are "is another one" [ ("_id_", 1); ("a_1", 0) ]

let%test_unit "serverStatus counts what was looked at and what came of it" =
  with_client @@ fun _ run ->
  hundred run;
  let before = run [ ("serverStatus", i 1) ] in
  let number path answer = match get ("metrics." ^ path) answer with Bson.Int64 n -> Int64.to_int n | _ -> fail (path ^ " is no number") in
  ok "a scan" (run (find [ ("b", i 1) ]));
  ok "by an index" (run (find [ ("a", i 1) ]));
  ok "changed" (run [ ("update", s "c"); ("updates", l [ d [ ("q", d [ ("a", i 1) ]); ("u", d [ ("$set", d [ ("x", i 1) ]) ]); ("multi", yes) ] ]) ]);
  ok "removed" (run [ ("delete", s "c"); ("deletes", l [ d [ ("q", d [ ("a", i 2) ]); ("limit", i 0) ] ]) ]);
  let after = run [ ("serverStatus", i 1) ] in
  let more path = number path after - number path before in
  List.iter
    (fun (path, n) -> check_eq path ~show:string_of_int ~expected:n ~got:(more path))
    [ ("queryExecutor.scanned", 30); ("queryExecutor.scannedObjects", 130); ("queryExecutor.collectionScans.total", 1); ("document.returned", 11); ("document.inserted", 0);
      ("document.updated", 10); ("document.deleted", 10); ("commands.find.total", 2); ("commands.find.failed", 0) ]

let%test_unit "what is slow is told with its plan" =
  with_client @@ fun server run ->
  hundred run;
  ok "from the first millisecond on" (run [ ("profile", i 0); ("slowms", i 0) ]);
  ignore (run (find [ ("a", i 1) ]));
  let is_it (e : Event.t) =
    match e.what with
    | Slow { command = "find"; plan = Some "IXSCAN { a: 1 }"; keys = 10; documents = 10; returned = Some 10; error = None; _ } -> true
    | _ -> false
  in
  check "the find" (List.exists is_it !(server.events))

let () = exit (run ())
