open Support

(* two clients of a server that fails on demand: what they are answered in full, or None if the connection ends instead *)
let with_failing f =
  with_server ~replica_set:(Burrow_server.replica_set "rs") ~test_commands:true (fun server ->
      let client = ref (server.connect ()) in
      let ask ?(db = "t") command =
        match Client.ask !client ~db command with
        | answer -> Some answer
        | exception (End_of_file | Eio.Io _) -> client := server.connect (); None
      in
      let answer ?db command = match ask ?db command with Some answer -> answer | None -> fail "the connection was closed" in
      let point ?(name = "failCommand") ?(data = []) mode = answer ~db:"admin" [ ("configureFailPoint", s name); ("mode", mode); ("data", d data) ] in
      f server ~ask ~answer ~point)

let once = d [ ("times", i 1) ]
let commands names = ("failCommands", l (List.map s names))
let insert x = [ ("insert", s "c"); ("documents", l [ d [ ("_id", i x) ] ]) ]
let count = [ ("count", s "c") ]
let numbered n = [ ("lsid", d [ ("id", Bson.Binary { subtype = 4; data = String.make 16 'x' }) ]); ("txnNumber", Bson.Int64 (Int64.of_int n)) ]
let label name = l [ s name ]

let%test_unit "only an endpoint that is opened for it fails on demand" =
  with_client (fun server run ->
      let admin command = Client.run (server.connect ()) ~db:"admin" command in
      refused 59 (fun () -> admin [ ("configureFailPoint", s "failCommand"); ("mode", s "off") ]);
      is "what drivers look at" "enableTestCommands" (Bson.bool false) (admin [ ("getParameter", i 1); ("enableTestCommands", i 1) ]);
      ignore (run (insert 1)))

let%test_unit "commands are refused, as often as asked, with the labels that go with the error" =
  with_failing (fun _ ~ask:_ ~answer ~point ->
      ignore (point once ~data:[ commands [ "insert"; "find" ]; ("errorCode", i 91) ]);
      let a = answer (insert 1 @ numbered 1) in
      is "refused" "code" (i 91) a;
      is "a numbered write can be sent again" "errorLabels" (label "RetryableWriteError") a;
      is "and is done now" "n" (i 1) (answer (insert 1 @ numbered 1));
      is "so often it has happened" "count" (i 1) (point (d [ ("skip", i 1) ]) ~data:[ commands [ "findandmodify" ]; ("errorCode", i 112); ("errorLabels", label "mine") ]);
      let modify = [ ("findAndModify", s "c"); ("query", d []); ("remove", yes) ] in
      is "one passes" "ok" (Bson.Float 1.) (answer modify);
      is "the next does not, by whatever name" "code" (i 112) (answer modify);
      is "the labels can be given" "errorLabels" (label "mine") (answer modify);
      ignore (point (s "off"));
      is "over" "ok" (Bson.Float 1.) (answer modify);
      ignore (point once ~data:[ commands [ "count" ]; ("errorCode", i 10107) ]);
      is "a driver sees that it is the primary all the same" "topologyVersion" (get "topologyVersion" (answer [ ("hello", i 1) ])) (answer count))

let%test_unit "a connection is lost before a command, or after a write" =
  with_failing (fun _ ~ask ~answer ~point ->
      ignore (point once ~data:[ commands [ "insert" ]; ("closeConnection", yes) ]);
      check "no answer" (ask (insert 1) = None);
      is "nothing was written" "n" (i 0) (answer count);
      ignore (point once ~name:"onPrimaryTransactionalWrite");
      check "no answer" (ask (insert 1 @ numbered 1) = None);
      is "it was written" "n" (i 1) (answer count);
      is "and is not written again" "retriedStmtIds" (l [ i 0 ]) (answer (insert 1 @ numbered 1));
      ignore (point once ~name:"onPrimaryTransactionalWrite" ~data:[ ("failBeforeCommitExceptionCode", i 1) ]);
      check "no answer" (ask (insert 2 @ numbered 2) = None);
      is "it was not written" "n" (i 1) (answer count);
      is "and is now" "n" (i 1) (answer (insert 2 @ numbered 2)))

let%test_unit "a command waits, or is done with a write concern error" =
  with_failing (fun _ ~ask:_ ~answer ~point ->
      let error = d [ ("code", i 64); ("errmsg", s "too slow") ] in
      ignore (point once ~data:[ commands [ "insert" ]; ("writeConcernError", error) ]);
      let a = answer (insert 1) in
      is "done" "n" (i 1) a;
      is "not surely" "writeConcernError" error a;
      let passing = ("writeConcernError", d [ ("code", i 91); ("errmsg", s "going down") ]) in
      ignore (point (d [ ("times", i 2) ]) ~data:[ commands [ "insert" ]; passing ]);
      is "a numbered one can be sent again" "errorLabels" (label "RetryableWriteError") (answer (insert 2 @ numbered 1));
      is "but not alone out of a transaction" "errorLabels" Null
        (answer (insert 3 @ numbered 2 @ [ ("startTransaction", yes); ("autocommit", Bson.bool false) ]));
      let wait = [ ("blockConnection", yes); ("blockTimeMS", i 30) ] in
      ignore (point once ~data:(commands [ "count" ] :: wait));
      let began = Unix.gettimeofday () in
      is "answered" "n" (i 2) (answer count);
      check "later" (Unix.gettimeofday () -. began >= 0.03);
      ignore (point once ~data:(commands [ "count" ] :: wait));
      is "out of time meanwhile" "code" (i 50) (answer (count @ [ ("maxTimeMS", i 5) ]));
      let limited = answer [ ("find", s "c"); ("batchSize", i 0); ("maxTimeMS", i 60_000) ] in
      ignore (point (s "alwaysOn") ~name:"maxTimeAlwaysTimeOut");
      is "and so is the rest of a query" "code" (i 50) (answer [ ("getMore", cursor limited); ("collection", s "c") ]);
      is "but not what has no limit" "n" (i 2) (answer count))

let%test_unit "a change stream is told whether it can go on" =
  with_failing (fun _ ~ask:_ ~answer ~point ->
      ignore (answer (insert 1));
      let stream = [ ("aggregate", s "c"); ("pipeline", l [ d [ ("$changeStream", d []) ] ]); ("cursor", d []) ] in
      let refused_next first code =
        ignore (point once ~name:"failGetMoreAfterCursorCheckout" ~data:[ ("errorCode", i code) ]);
        answer [ ("getMore", cursor first); ("collection", s "c") ]
      in
      is "it can" "errorLabels" (label "ResumableChangeStreamError") (refused_next (answer stream) 234);
      is "it cannot" "errorLabels" (label "NonResumableChangeStreamError") (refused_next (answer stream) 286);
      is "not said of an error of its own" "errorLabels" Null (refused_next (answer stream) 2);
      is "nor to other cursors" "errorLabels" Null (refused_next (answer [ ("find", s "c"); ("batchSize", i 0) ]) 234);
      ignore (point once ~data:[ commands [ "aggregate" ]; ("errorCode", i 91) ]);
      is "it can begin again" "errorLabels" (label "ResumableChangeStreamError") (answer stream))

let%test_unit "one program is meant, or one collection" =
  with_failing (fun server ~ask:_ ~answer ~point ->
      let other = server.connect () in
      let of_itself = [ ("driver", d [ ("name", s "ours"); ("version", s "1") ]); ("os", d [ ("type", s "any") ]) ] in
      let hello = [ ("hello", i 1); ("client", d (("application", d [ ("name", s "shop") ]) :: of_itself)) ] in
      ignore (point (s "alwaysOn") ~data:[ commands [ "hello"; "count" ]; ("appName", s "shop"); ("namespace", s "t.c"); ("errorCode", i 91) ]);
      is "not this one" "n" (i 0) (answer count);
      ignore (Client.run other ~db:"admin" hello);
      refused 91 (fun () -> Client.run other ~db:"t" count);
      is "another collection" "n" (i 0) (Client.run other ~db:"t" [ ("count", s "d") ]);
      ignore (point (s "alwaysOn") ~data:[ commands [ "hello" ]; ("appName", s "shop"); ("errorCode", i 91) ]);
      refused 91 (fun () -> Client.run (server.connect ()) ~db:"admin" hello))

let%test_unit "what is wrong with a fail point is said" =
  with_failing (fun _ ~ask:_ ~answer:_ ~point ->
      let code what expected answer = is what "code" (i expected) answer in
      code "unknown" 266 (point ~name:"failEverything" once);
      code "unknown mode" 2 (point (s "sometimes"));
      code "no mode" 2 (point (d []));
      code "negative" 2 (point (d [ ("times", i (-1)) ]));
      code "no number" 14 (point (d [ ("times", s "1") ]));
      code "chance" 2 (point (d [ ("activationProbability", i 2) ])))

let () = exit (run ())
