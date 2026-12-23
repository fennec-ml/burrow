open Support

let insert ?(into = "c") id = [ ("insert", s into); ("documents", l [ d [ ("_id", id); ("n", i 1) ] ]) ]

let watch ?(from = s "c") ?(more = []) ?(stages = []) run =
  run [ ("aggregate", from); ("pipeline", l (d [ ("$changeStream", d more) ] :: stages)); ("cursor", d []) ]

let next ?(from = "c") ?(wait = 0) run id = run [ ("getMore", id); ("collection", s from); ("maxTimeMS", i wait) ]
let kinds answer = List.map (fun e -> match (get "operationType" e, get "documentKey._id" e) with String k, Null -> k | String k, id -> k ^ " " ^ Bson.to_string id | _ -> "?") (batch answer)
let same what expected got = check_eq what ~show:(String.concat ", ") ~expected ~got

let%test_unit "what happens to a collection" =
  with_client ~log:Burrow.Oplog.usual (fun _ run ->
      ignore (run (insert (i 0)));
      let id = cursor (watch run) in
      same "nothing yet" [] (kinds (next run id));
      ignore (run (insert (i 1)));
      ignore (run (insert ~into:"other" (i 5)));
      let update u = ignore (run [ ("update", s "c"); ("updates", l [ d [ ("q", d [ ("_id", i 1) ]); ("u", d u) ] ]) ]) in
      update [ ("$set", d [ ("n", i 2); ("in", d [ ("a", l [ i 1; i 2 ]) ]) ]) ];
      update [ ("$push", d [ ("in.a", i 3) ]); ("$unset", d [ ("n", i 1) ]) ];
      update [ ("whole", yes) ];
      ignore (run [ ("delete", s "c"); ("deletes", l [ d [ ("q", d [ ("_id", i 0) ]); ("limit", i 1) ] ]) ]);
      let events = next run id in
      same "all of it" [ "insert 1"; "update 1"; "update 1"; "replace 1"; "delete 0" ] (kinds events);
      is "where" "cursor.nextBatch.0.ns" (d [ ("db", s "t"); ("coll", s "c") ]) events;
      is "the document" "cursor.nextBatch.0.fullDocument" (d [ ("_id", i 1); ("n", i 1) ]) events;
      is "what is new of it" "cursor.nextBatch.1.updateDescription.updatedFields" (d [ ("n", i 2); ("in", d [ ("a", l [ i 1; i 2 ]) ]) ]) events;
      is "an element" "cursor.nextBatch.2.updateDescription.updatedFields" (d [ ("in.a.2", i 3) ]) events;
      is "what is gone" "cursor.nextBatch.2.updateDescription.removedFields" (l [ s "n" ]) events;
      is "not the document, for who has not asked" "cursor.nextBatch.2.fullDocument" Null events;
      is "another in its place" "cursor.nextBatch.3.fullDocument" (d [ ("_id", i 1); ("whole", yes) ]) events;
      let after ?more n = watch run ~more:(("resumeAfter", get (Printf.sprintf "cursor.nextBatch.%d._id" n) events) :: Option.to_list more) in
      same "from an event on" [ "update 1"; "replace 1"; "delete 0" ] (kinds (after 1));
      same "from the last" [] (kinds (after 4));
      is "with the document as it is now" "cursor.firstBatch.0.fullDocument" (d [ ("_id", i 1); ("whole", yes) ]) (after 0 ~more:("fullDocument", s "updateLookup"));
      same "from the token of the batch" [] (kinds (watch run ~more:[ ("startAfter", get "cursor.postBatchResumeToken" events) ]));
      same "from the time of an event" [ "replace 1"; "delete 0" ] (kinds (watch run ~more:[ ("startAtOperationTime", get "cursor.nextBatch.3.clusterTime" events) ]));
      let at seconds = watch run ~more:[ ("startAtOperationTime", Bson.Timestamp { t = int_of_float (Unix.gettimeofday () +. seconds); i = 1 }) ] in
      check_eq "from long ago" ~show:string_of_int ~expected:6 ~got:(List.length (batch (at (-60.))));
      let later = cursor (at 60.) in
      let only stage = kinds (watch run ~more:[ ("resumeAfter", get "cursor.nextBatch.0._id" events) ] ~stages:[ d [ stage ] ]) in
      same "only some" [ "delete 0" ] (only ("$match", d [ ("operationType", s "delete") ]));
      refused 280 (fun () -> only ("$unset", s "_id"));
      refused 20 (fun () -> only ("$sort", d [ ("_id", i 1) ]));
      let all = cursor (watch ~from:(i 1) run) in
      ignore (run (insert ~into:"other" (i 6)));
      ignore (run [ ("drop", s "c") ]);
      same "of the database" [ "insert 6"; "drop" ] (kinds (next run all ~from:"$cmd.aggregate"));
      same "nothing of it, if it was to begin later" [] (kinds (next run later));
      let last = next run id in
      same "the end" [ "drop"; "invalidate" ] (kinds last);
      is "is one" "cursor.id" (i 0) last;
      let from name n = kinds (watch run ~more:[ (name, get (Printf.sprintf "cursor.nextBatch.%d._id" n) last) ]) in
      same "which comes again after the drop" [ "invalidate" ] (from "resumeAfter" 0);
      refused 260 (fun () -> from "resumeAfter" 1);
      let new_one = watch run ~more:[ ("startAfter", get "cursor.nextBatch.1._id" last) ] in
      same "after which a new one can begin" [] (kinds new_one);
      ignore (run (insert (i 7)));
      same "and again, from where it was" [ "insert 7" ] (kinds (watch run ~more:[ ("startAfter", get "cursor.postBatchResumeToken" new_one) ]));
      refused 40647 (fun () -> watch run ~more:[ ("resumeAfter", d [ ("x", i 1) ]) ]);
      refused 9 (fun () -> watch run ~more:[ ("resumeAfter", d [ ("_data", s "xy") ]) ]))

let%test_unit "where there cannot be one" =
  with_client ~log:Burrow.Oplog.usual (fun _ run ->
      ignore (run (insert (i 0)));
      let stage name spec = d [ (name, spec) ] in
      let stream = stage "$changeStream" (d []) and split = stage "$changeStreamSplitLargeEvent" (d []) and all = stage "$match" (d []) in
      let aggregate ?(from = s "c") stages = run [ ("aggregate", from); ("pipeline", l stages); ("cursor", d []) ] in
      refused 40602 (fun () -> aggregate [ all; stream ]);
      refused 40602 (fun () -> aggregate [ stream; stream ]);
      refused 40600 (fun () -> aggregate [ stage "$facet" (d [ ("a", l [ stream ]) ]) ]);
      refused 51047 (fun () -> aggregate [ stage "$lookup" (d [ ("from", s "c"); ("as", s "x"); ("pipeline", l [ stream ]) ]) ]);
      refused 31441 (fun () -> aggregate [ stage "$unionWith" (d [ ("coll", s "c"); ("pipeline", l [ stream ]) ]) ]);
      refused 20 (fun () -> aggregate [ split ]);
      refused 7182802 (fun () -> aggregate [ stream; split; all ]);
      refused 167 (fun () -> run [ ("create", s "v"); ("viewOn", s "c"); ("pipeline", l [ stream ]) ]);
      ignore (run [ ("create", s "v"); ("viewOn", s "c"); ("pipeline", l []) ]);
      refused 166 (fun () -> aggregate ~from:(s "v") [ stream ]);
      refused 73 (fun () -> aggregate ~from:(s "") [ stream ]);
      refused 17313 (fun () -> aggregate [ stream; stage "$match" (d [ ("$text", d [ ("$search", s "x") ]) ]) ]);
      let only = stage "$match" (d [ ("operationType", d [ ("$eq", s "insert") ]) ]) in
      is "a plan" "stages" (l [ stream; only ]) (run [ ("aggregate", s "c"); ("pipeline", l [ stream; only ]); ("explain", yes) ]))

let%test_unit "without a log the first stream begins one" =
  with_client (fun server run ->
      ignore (run (insert (i 0)));
      let engine () = Option.get (Burrow.Databases.find server.databases "t") in
      check "nobody has asked for one" (Burrow.Engine.log (engine ()) = None);
      let a_minute_ago = Bson.Timestamp { t = int_of_float (Unix.gettimeofday ()) - 60; i = 1 } in
      refused 286 (fun () -> watch run ~more:[ ("startAtOperationTime", a_minute_ago) ]);
      check "from now on" (Burrow.Engine.log (engine ()) = Some Burrow.Oplog.usual);
      let id = cursor (watch run) in
      ignore (run (insert (i 1)));
      same "it has what comes" [ "insert 1" ] (kinds (next run id)))

let%test_unit "in all databases" =
  with_server (fun server ->
      let client = server.connect () in
      let run ?(db = "t") command = Client.run client ~db command in
      ignore (run (insert (i 1)));
      let watch more = run ~db:"admin" [ ("aggregate", i 1); ("pipeline", l [ d [ ("$changeStream", d (("allChangesForCluster", yes) :: more)) ] ]); ("cursor", d []) ] in
      let id = cursor (watch []) in
      let next () = run ~db:"admin" [ ("getMore", id); ("collection", s "$cmd.aggregate"); ("maxTimeMS", i 1000) ] in
      ignore (run ~db:"new" (insert (i 2)));
      let first = next () in
      same "of one that is new" [ "insert 2" ] (kinds first);
      ignore (run (insert (i 3)));
      ignore (run ~db:"new" (insert (i 4)));
      ignore (run (insert (i 5)));
      let second = next () in
      let second = kinds second @ if List.length (batch second) < 3 then kinds (next ()) else [] in
      same "one after the other" [ "insert 3"; "insert 4"; "insert 5" ] second;
      same "each goes on where it was" second (kinds (watch [ ("resumeAfter", get "cursor.nextBatch.0._id" first) ]));
      ignore (run ~db:"new" [ ("dropDatabase", i 1) ]);
      same "the end of one is not that of all" [ "drop"; "dropDatabase" ] (kinds (next ()));
      refused 72 (fun () -> run [ ("aggregate", i 1); ("pipeline", l [ d [ ("$changeStream", d [ ("allChangesForCluster", yes) ]) ] ]); ("cursor", d []) ]))

let%test_unit "it waits for something to happen" =
  with_server (fun server ->
      let one = Client.run (server.connect ()) ~db:"t" and other = Client.run (server.connect ()) in
      ignore (one (insert (i 0)));
      let id = cursor (watch one) in
      let waits () = get "inprog.0.op" (other ~db:"admin" [ ("currentOp", i 1); ("op", s "getmore") ]) = s "getmore" in
      let other = other ~db:"t" in
      let start = Unix.gettimeofday () in
      same "for so long" [] (kinds (next one id ~wait:100));
      check "at least" (Unix.gettimeofday () -. start >= 0.1);
      Eio.Fiber.both
        (fun () -> same "and no longer" [ "insert 1" ] (kinds (next one id ~wait:10_000)))
        (fun () ->
          while not (waits ()) do Eio_unix.sleep 0.005 done;
          refused 143 (fun () -> next other id);
          ignore (other (insert (i 1)))))

let%test_unit "an answer says until when nothing has happened" =
  with_client ~log:Burrow.Oplog.usual (fun _ run ->
      ignore (run (insert (i 0)));
      let one = watch run and all = watch run ~from:(i 1) in
      let until answer = (Resume_token.of_bson (get "cursor.postBatchResumeToken" answer)).time in
      let now = Burrow.Clock.now () in
      let nothing = next run (cursor one) ~wait:5 in
      check "also if it waited" (kinds nothing = [] && until nothing >= now);
      ignore (run (insert ~into:"other" (i 1)));
      let other = next run (cursor all) ~from:"$cmd.aggregate" in
      check "and behind an event" (List.length (batch other) = 1 && until other > until nothing);
      ignore (run (insert (i 2)));
      let from answer = kinds (watch run ~from:(i 1) ~more:[ ("resumeAfter", get "cursor.postBatchResumeToken" answer) ]) in
      same "from where all that comes later is told" [ "insert 1"; "insert 2" ] (from nothing);
      same "and nothing else" [ "insert 2" ] (from other))

(* Drivers keep it as that of the event which they gave out last, and programs compare the two. *)
let%test_unit "the token of an answer is that of its last event, if nothing was written after that" =
  with_client ~log:Burrow.Oplog.usual (fun _ run ->
      ignore (run (insert (i 0)));
      let after write =
        let stream = cursor (watch run) in
        write ();
        let answer = next run stream in
        let last = List.nth (batch answer) (List.length (batch answer) - 1) in
        (Resume_token.of_bson (get "cursor.postBatchResumeToken" answer), Resume_token.of_bson (get "_id" last))
      in
      let token, last = after (fun () -> ignore (run (insert (i 1)))) in
      check "of one write" (token = last);
      let token, last = after (fun () -> ignore (run [ ("insert", s "c"); ("documents", l [ d [ ("_id", i 2) ]; d [ ("_id", i 3) ] ]) ])) in
      check "of several at once" (token = last);
      let token, last = after (fun () -> ignore (run (insert (i 4))); ignore (run (insert ~into:"other" (i 4)))) in
      check "and what is not for it has its time" (token.event = None && token.time > last.time))

let%test_unit "nothing is lost, however short it waits" =
  with_server (fun server ->
      let one = Client.run (server.connect ()) ~db:"t" and other = Client.run (server.connect ()) ~db:"t" in
      let id = cursor (watch one) and rounds = List.init 20 Fun.id in
      (* so much that is not for it that the time is over while it still reads *)
      let not_for_it = l (List.init 4000 (fun n -> d [ ("n", i n) ])) in
      let write n = ignore (other [ ("insert", s "others"); ("documents", not_for_it) ]); ignore (other (insert (i n))) in
      let rec heard all = if List.compare_lengths all rounds >= 0 then all else heard (all @ kinds (next one id ~wait:1)) in
      Eio.Fiber.both (fun () -> same "each of them once" (List.map (Printf.sprintf "insert %d") rounds) (heard [])) (fun () -> List.iter write rounds))

let%test_unit "it hears at once, also of what another process writes" =
  with_server (fun server ->
      let one = Client.run (server.connect ()) ~db:"t" and other = Client.run (server.connect ()) ~db:"t" in
      ignore (one (insert (i 0)));
      let ids = List.init 50 (fun _ -> cursor (watch one)) in
      let heard = List.map (fun id -> (Client.run (server.connect ()) ~db:"t", id)) ids in
      let took = ref 0. in
      Eio.Fiber.both
        (fun () -> Eio.Fiber.List.iter (fun (run, id) -> same "every one of them" [ "insert 1" ] (kinds (next run id ~wait:10_000))) heard; took := Unix.gettimeofday () -. !took)
        (fun () -> Eio_unix.sleep 0.1; took := Unix.gettimeofday (); ignore (other (insert (i 1))));
      check (Printf.sprintf "it took %.3f s" !took) (!took < 5.))

(* streams of the database t without a server, and the writing of documents that have these numbers *)
let with_streams f =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let dbs = Burrow.Databases.at ~sw ~durability:No_sync (directory ()) in
  let e = Burrow.Databases.get dbs "t" in
  let c = Burrow.Engine.collection e "c" in
  let listeners = Listeners.make ~sw () in
  let open_ more = Changes.open_ dbs listeners (Change_options.read ~db:"t" ~collection:None (d more)) (Change_stages.compile []) in
  f e c ~open_ ~write:(List.iter (fun n -> ignore (Burrow.Engine.insert e c (d [ ("_id", i n) ]))))

let%test_unit "what the log does not have any more" =
  with_streams (fun e c ~open_ ~write ->
      write [ 0 ];
      let first = Changes.token (open_ []) in
      ignore (Burrow.Engine.remove e c (d []));
      write (List.init 20 Fun.id);
      check "it goes on while the log does" (List.length (Changes.next (open_ [ ("resumeAfter", first) ]) ~docs:100 ()) = 21))

let%test_unit "a look ends, however fast others write" =
  with_streams (fun _ _ ~open_ ~write ->
      let stream = open_ [] and next = ref 2 in
      write [ 0; 1 ];
      (* something new is there whenever it has read something *)
      let look () = List.length (Changes.next stream ~docs:1000 ~pace:(fun () -> write [ !next ]; incr next) ()) in
      check_eq "with what there was when it began" ~show:string_of_int ~expected:2 ~got:(look ());
      let written = !next in
      check_eq "and the others the next time" ~show:string_of_int ~expected:(written - 2) ~got:(look ()))

let () = exit (run ())
