open Support
module Engine = Burrow.Engine

let insert n = [ ("insert", s "c"); ("documents", l [ d [ ("_id", i n) ] ]) ]
let level ?at () = ("readConcern", d (("level", s "snapshot") :: match at with Some time -> [ ("atClusterTime", time) ] | None -> []))
let find ?at ?(more = []) () = ("find", s "c") :: level ?at () :: more
let distinct ?at () = [ ("distinct", s "c"); ("key", s "_id"); level ?at () ]
let count ?at ?(last = []) () = [ ("aggregate", s "c"); ("pipeline", l (last @ [ d [ ("$count", s "n") ] ])); ("cursor", d []); level ?at () ]
let time = get "cursor.atClusterTime"

let with_client f =
  with_server ~replica_set:(Burrow_server.replica_set "rs") (fun server ->
      let c = server.connect () in
      f server (fun command -> Client.run c ~db:"t" command))

let%test_unit "the same is read again, whatever was written since" =
  with_client (fun _ run ->
      ignore (run (insert 1));
      let first = run (find ()) in
      let at = time first in
      ignore (run (insert 2));
      let second = run (distinct ()) in
      ignore (run (insert 3));
      is "found" "cursor.firstBatch" (l [ d [ ("_id", i 1) ] ]) (run (find ~at ()));
      is "told again" "cursor.atClusterTime" at (run (find ~at ()));
      is "of the second" "values" (l [ i 1; i 2 ]) (run (distinct ~at:(get "atClusterTime" second) ()));
      is "counted in the first" "cursor.firstBatch.0.n" (i 1) (run (count ~at ()));
      is "counted now" "cursor.firstBatch.0.n" (i 3) (run (count ()));
      ignore (run (("aggregate", s "c") :: ("pipeline", l [ d [ ("$out", s "copy") ] ]) :: ("cursor", d []) :: [ level ~at () ]));
      is "written from it" "n" (i 1) (run [ ("count", s "copy") ]))

(* as a mongod does it, which was asked *)
let%test_unit "whatever becomes of the collection" =
  with_client (fun _ run ->
      ignore (run (insert 1));
      let at = time (run (find ())) in
      List.iter
        (fun (what, command) ->
          ignore (run command);
          is what "cursor.firstBatch" (l [ d [ ("_id", i 1) ] ]) (run (find ~at ())))
        [ ("another one is made", [ ("create", s "other") ]); ("that is dropped", [ ("drop", s "other") ]);
          ("it has an index", [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("x", i 1) ]); ("name", s "x") ] ]) ]);
          ("that is dropped", [ ("dropIndexes", s "c"); ("index", s "x") ]);
          ("it has a rule", [ ("collMod", s "c"); ("validator", d [ ("_id", d [ ("$gt", i 1) ]) ]) ]);
          ("it is dropped", [ ("drop", s "c") ]); ("another one has its name", insert 2) ])

let%test_unit "a cursor goes on in what it began with" =
  with_client (fun _ run ->
      let goes_on changed =
        List.iter (fun n -> ignore (run (insert n))) [ 1; 2; 3 ];
        let first = run (find ~more:[ ("batchSize", i 1) ] ()) in
        ignore (run changed);
        let next = run [ ("getMore", cursor first); ("collection", s "c"); level ~at:(time first) () ] in
        check_eq "the others" ~show:Bson.to_string ~expected:(l [ i 2; i 3 ]) ~got:(ids next);
        is "at the same time" "cursor.atClusterTime" (time first) next
      in
      goes_on [ ("delete", s "c"); ("deletes", l [ d [ ("q", d []); ("limit", i 0) ] ]) ];
      goes_on [ ("drop", s "c") ])

let%test_unit "a time that nobody has" =
  with_client (fun server run ->
      ignore (run (insert 1));
      let before = get "cursor.atClusterTime" (run (find ())) in
      let at t n = Bson.Timestamp { t; i = n } in
      refused 239 (fun () -> run (find ~at:(at 1 1) ()));
      refused 72 (fun () -> run (find ~at:(at 0 0) ()));
      refused 72 (fun () -> run (find ~at:(at 0xFFFFFFF0 1) ()));
      refused 14 (fun () -> run (find ~at:(i 5) ()));
      refused 72 (fun () -> run [ ("find", s "c"); ("readConcern", d [ ("atClusterTime", before) ]) ]);
      refused 72 (fun () -> run [ ("count", s "c"); level () ]);
      refused 72 (fun () -> run [ ("aggregate", i 1); ("pipeline", l [ d [ ("$listLocalSessions", d []) ] ]); ("cursor", d []); level () ]);
      check "of a database that is not there" (batch (Client.run (server.connect ()) ~db:"none" (find ())) = []))

let%test_unit "how long one is kept" =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let e = Engine.open_ ~sw ~durability:No_sync ~log:Burrow.Oplog.usual (directory ()) and all = Snapshots.none () in
  let c = Engine.collection e "c" in
  let add () = ignore (Engine.insert e c (d [])) in
  let now () = Snapshots.take all (Some e) None in
  let count state = Engine.count e ?tx:(Snapshots.tx state) c (d []) in
  let read state = Snapshots.reading state (fun () -> count state) in
  add ();
  let first = now () in
  for _ = 1 to 1000 do ignore (now ()) done;
  check "as long as nothing is written there is one for all" (read first = 1);
  add ();
  let second = now () in
  check "each its own" (read first = 1 && read second = 2);
  for _ = 1 to 200 do add (); ignore (now ()) done;
  refused 239 (fun () -> read first);
  let last = now () in
  check "who is reading comes to an end" (Snapshots.reading last (fun () -> Snapshots.end_all all; count last) = 202);
  refused 239 (fun () -> read last)
