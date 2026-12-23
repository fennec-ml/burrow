open Support

let insert ?(into = "c") id = [ ("insert", s into); ("documents", l [ d [ ("_id", id); ("n", i 1) ] ]) ]

let watch ?(from = s "c") ?(more = []) ?(stages = []) run =
  run [ ("aggregate", from); ("pipeline", l (d [ ("$changeStream", d more) ] :: stages)); ("cursor", d []) ]

let next ?(from = "c") ?(wait = 0) run id = run [ ("getMore", id); ("collection", s from); ("maxTimeMS", i wait) ]
let kinds answer = List.map (fun e -> match (get "operationType" e, get "documentKey._id" e) with String k, Null -> k | String k, id -> k ^ " " ^ Bson.to_string id | _ -> "?") (batch answer)
let same what expected got = check_eq what ~show:(String.concat ", ") ~expected ~got

let%test_unit "what happens to a collection" =
  with_client (fun _ run ->
      ignore (run (insert (i 0)));
      let id = cursor (watch run) in
      same "nothing yet" [] (kinds (next run id));
      ignore (run (insert (i 1)));
      ignore (run (insert ~into:"other" (i 5)));
      ignore (run [ ("update", s "c"); ("updates", l [ d [ ("q", d [ ("_id", i 1) ]); ("u", d [ ("$set", d [ ("n", i 2) ]) ]) ] ]) ]);
      ignore (run [ ("delete", s "c"); ("deletes", l [ d [ ("q", d [ ("_id", i 0) ]); ("limit", i 1) ] ]) ]);
      let events = next run id in
      same "all of it" [ "insert 1"; "update 1"; "delete 0" ] (kinds events);
      is "where" "cursor.nextBatch.0.ns" (d [ ("db", s "t"); ("coll", s "c") ]) events;
      is "the document" "cursor.nextBatch.1.fullDocument.n" (i 2) events;
      is "and what is new of it" "cursor.nextBatch.1.updateDescription.updatedFields.n" (i 2) events;
      is "gone" "cursor.nextBatch.2.fullDocument" Null events;
      let after n = watch run ~more:[ ("resumeAfter", get (Printf.sprintf "cursor.nextBatch.%d._id" n) events) ] in
      same "from an event on" [ "update 1"; "delete 0" ] (kinds (after 0));
      same "from the last" [] (kinds (after 2));
      same "from the token of the batch" [] (kinds (watch run ~more:[ ("startAfter", get "cursor.postBatchResumeToken" events) ]));
      let at seconds = watch run ~more:[ ("startAtOperationTime", Bson.Timestamp { t = int_of_float (Unix.gettimeofday () +. seconds); i = 1 }) ] in
      check_eq "from a time on" ~show:string_of_int ~expected:4 ~got:(List.length (batch (at (-60.))));
      same "from later on" [] (kinds (at 60.));
      same "only some" [ "delete 0" ]
        (kinds (watch run ~more:[ ("resumeAfter", get "cursor.nextBatch.0._id" events) ] ~stages:[ d [ ("$match", d [ ("operationType", s "delete") ]) ] ]));
      let all = cursor (watch ~from:(i 1) run) in
      ignore (run (insert ~into:"other" (i 6)));
      ignore (run [ ("drop", s "c") ]);
      same "of the database" [ "insert 6"; "drop" ] (kinds (next run all ~from:"$cmd.aggregate"));
      let last = next run id in
      same "the end" [ "drop"; "invalidate" ] (kinds last);
      is "is one" "cursor.id" (i 0) last;
      refused 50811 (fun () -> watch run ~more:[ ("resumeAfter", d [ ("_data", s "82") ]); ("startAfter", d []) ] |> fun _ -> watch run ~more:[ ("resumeAfter", d [ ("x", i 1) ]) ]);
      refused 72 (fun () -> watch run ~more:[ ("fullDocumentBeforeChange", s "required") ]))

let%test_unit "it waits for something to happen" =
  with_server (fun server ->
      let one = Client.run (server.connect ()) ~db:"t" and other = Client.run (server.connect ()) ~db:"t" in
      ignore (one (insert (i 0)));
      let id = cursor (watch one) in
      let start = Unix.gettimeofday () in
      same "for so long" [] (kinds (next one id ~wait:100));
      check "at least" (Unix.gettimeofday () -. start >= 0.1);
      Eio.Fiber.both
        (fun () -> same "and no longer" [ "insert 1" ] (kinds (next one id ~wait:10_000)))
        (fun () ->
          Eio_unix.sleep 0.05;
          refused 143 (fun () -> next other id);
          ignore (other (insert (i 1)))))

let%test_unit "what the log does not have any more" =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let e = Burrow.Engine.open_ ~sw ~durability:No_sync ~oplog_keep:5 (directory ()) in
  let c = Burrow.Engine.collection e "c" in
  let write n = List.iter (fun n -> ignore (Burrow.Engine.insert e c (d [ ("_id", i n) ]))) (List.init n Fun.id) in
  write 1;
  let first = Changes.resume_token (Changes.open_ e ~db:"t" ~only:None (d []) []) in
  let all = cursor in ignore all;
  ignore (Burrow.Engine.remove e c (d []));
  write 20;
  refused 286 (fun () -> Changes.open_ e ~db:"t" ~only:None (d [ ("resumeAfter", first) ]) [])

let () = exit (run ())
