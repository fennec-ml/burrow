open Support

let rs ?begun () = Burrow_server.replica_set ?begun "rs0"
let admin server = Client.run (server.connect ()) ~db:"admin"
let hello run = run [ ("hello", i 1) ]
let wanted ?(name = "rs0") ?(more = []) host = d ([ ("_id", s name); ("members", l [ d [ ("_id", i 0); ("host", s host) ] ]) ] @ more)

let%test_unit "one that a program offers is begun" =
  with_server ~replica_set:(rs ()) (fun server ->
      let run = admin server in
      is "its name" "setName" (s "rs0") (hello run);
      is "itself" "members.0.stateStr" (s "PRIMARY") (run [ ("replSetGetStatus", i 1) ]);
      refused 23 (fun () -> run [ ("replSetInitiate", wanted "a:1") ]))

let%test_unit "one that somebody has to begin, who is told what mongod says" =
  let dir = directory () in
  with_server ~dir ~replica_set:(rs ~begun:false ()) (fun server ->
      let run = admin server in
      refused 94 (fun () -> run [ ("replSetGetStatus", i 1) ]);
      refused 94 (fun () -> run [ ("replSetGetConfig", i 1) ]);
      is "but writes" "isWritablePrimary" yes (hello run);
      refused 93 (fun () -> run [ ("replSetInitiate", wanted ~name:"rs1" "a:1") ]);
      refused 93 (fun () -> run [ ("replSetInitiate", d [ ("_id", s "rs0"); ("members", l []) ]) ]);
      let two = l [ d [ ("_id", i 0); ("host", s "a:1") ]; d [ ("_id", i 1); ("host", s "b:1") ] ] in
      refused 93 (fun () -> run [ ("replSetInitiate", d [ ("_id", s "rs0"); ("members", two) ]) ]);
      ignore (run [ ("replSetInitiate", wanted "db.example.com") ]);
      is "where clients are to go" "me" (s "db.example.com:27017") (hello run);
      refused 23 (fun () -> run [ ("replSetInitiate", wanted "a:1") ]);
      let version n = [ ("version", i n) ] in
      refused 103 (fun () -> run [ ("replSetReconfig", wanted ~more:(version 1) "a:1") ]);
      ignore (run [ ("replSetReconfig", wanted ~more:(version 2) "a:1") ]);
      is "now there" "hosts" (l [ s "a:1" ]) (hello run);
      ignore (run [ ("replSetReconfig", wanted ~more:(version 1) "b:1"); ("force", yes) ]));
  with_server ~dir ~replica_set:(rs ~begun:false ()) (fun server ->
      let conf = admin server [ ("replSetGetConfig", i 1) ] in
      is "is kept" "config.members.0.host" (s "b:1") conf;
      is "with all that is usual" "config.settings.electionTimeoutMillis" (i 10_000) conf)

let%test_unit "without a configuration each client is told where it came by" =
  with_server ~replica_set:(rs ~begun:false ()) (fun server ->
      let run = admin server in
      let answer = run [ ("replSetInitiate", d []) ] in
      check_eq "what it says of itself" ~show:Bson.to_string ~equal:Bson.equal ~expected:(get "me" answer) ~got:(get "me" (hello run));
      is "is not written down" "cursor.firstBatch.0.members.0.host" Null (Client.run (server.connect ()) ~db:"local" [ ("find", s "system.replset") ]))

let set what = [ ("setDefaultRWConcern", i 1); ("defaultWriteConcern", d what) ]

let%test_unit "it is the primary at all times" =
  with_server ~replica_set:(rs ()) (fun server ->
      let step_down seconds more () = admin server ([ ("replSetStepDown", i seconds) ] @ more) in
      let forced = ("force", yes) and catch_up seconds = ("secondaryCatchUpPeriodSecs", i seconds) in
      refused 2 (step_down 9 []);
      refused 262 (step_down 10 []);
      refused 2 (step_down (-1) [ forced ]);
      refused 2 (step_down 4 [ forced; catch_up 5 ]);
      refused 72 (step_down 5 [ forced ]))

let%test_unit "what counts for a write that says nothing" =
  let dir = directory () and shown = [ ("getDefaultRWConcern", i 1) ] in
  with_server ~dir ~replica_set:(rs ()) (fun server ->
      let run = admin server in
      let first = run shown in
      is "of a set" "defaultWriteConcern.w" (s "majority") first;
      is "nobody chose it" "defaultWriteConcernSource" (s "implicit") first;
      refused 2 (fun () -> run (set [ ("w", i 0) ]));
      refused 2 (fun () -> run (set [ ("j", yes) ]));
      (* there is never a second member *)
      refused 100 (fun () -> run (set [ ("w", i 2) ]));
      is "there is nothing to forget yet" "defaultWriteConcernSource" (s "implicit") (run (set []));
      is "is told" "defaultWriteConcern.w" (i 1) (run (set [ ("w", i 1) ]));
      refused 20 (fun () -> run (set [])));
  with_server ~dir ~replica_set:(rs ()) (fun server ->
      let again = admin server shown in
      is "is kept" "defaultWriteConcern.w" (i 1) again;
      is "somebody chose it" "defaultWriteConcernSource" (s "global") again);
  with_server (fun server -> refused 51300 (fun () -> admin server shown); refused 51300 (fun () -> admin server (set [ ("w", i 1) ])))

let () = exit (run ())
