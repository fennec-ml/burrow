(* Several databases: names, other names, and their end. *)

open Support

(* what one says to several databases *)
let with_databases f =
  with_server (fun server ->
      let c = server.connect () in
      f (fun db command -> Client.run c ~db command))

let insert run db name ids = ignore (run db [ ("insert", s name); ("documents", l (List.map (fun n -> d [ ("_id", i n); ("n", i (n * 10)) ]) ids)) ])
let found run db name = ids (run db [ ("find", s name) ])
let names run db = List.map (get "name") (batch (run db [ ("listCollections", i 1); ("nameOnly", yes) ]))
let check_docs what expected got = check_eq what ~show:Bson.to_string ~equal:Bson.equal ~expected:(l (List.map i expected)) ~got
let rename run ?(more = []) from into = run "admin" ([ ("renameCollection", s from); ("to", s into) ] @ more)

let%test_unit "names that differ only in case are one name" =
  with_databases @@ fun run ->
  insert run "shop" "c" [ 1 ];
  check_docs "who reads finds nothing" [] (found run "Shop" "c");
  refused 13297 (fun () -> insert run "Shop" "c" [ 2 ]);
  refused 13297 (fun () -> run "SHOP" [ ("create", s "c") ]);
  refused 13297 (fun () -> rename run "shop.c" "Shop.c");
  ignore (run "Shop" [ ("dropDatabase", i 1) ]);
  check_docs "that was not this one" [ 1 ] (found run "shop" "c")

let%test_unit "from one database into another" =
  with_databases @@ fun run ->
  insert run "shop" "c" [ 1; 2 ];
  let index = d [ ("key", d [ ("n", i 1) ]); ("name", s "by n"); ("unique", yes) ] in
  ignore (run "shop" [ ("createIndexes", s "c"); ("indexes", l [ index ]) ]);
  ignore (rename run "shop.c" "other.c");
  check_docs "its documents" [ 1; 2 ] (found run "other" "c");
  is "its index" "cursor.firstBatch.1" (d [ ("v", i 2); ("key", d [ ("n", i 1) ]); ("name", s "by n"); ("unique", yes) ]) (run "other" [ ("listIndexes", s "c") ]);
  is "which refuses" "writeErrors.0.code" (i 11000) (run "other" [ ("insert", s "c"); ("documents", l [ d [ ("_id", i 3); ("n", i 10) ] ]) ]);
  check "and it is no longer there" (names run "shop" = []);
  refused 26 (fun () -> rename run "shop.c" "other.c");
  refused 26 (fun () -> rename run "nowhere.c" "other.d")

let%test_unit "names that none can have" =
  with_databases @@ fun run ->
  insert run "shop" "c" [ 1 ];
  let may_not code names = List.iter (fun name -> refused code (fun () -> rename run "shop.c" name)) names in
  may_not 73 [ ""; "shop"; "shop."; ".c"; "shop..c"; "a b.c" ];
  may_not 20 [ "shop.a$b"; "shop.system.x"; "shop.system.js"; "shop.c"; "shop." ^ String.make 251 'x' ];
  ignore (rename run "shop.c" ("shop." ^ String.make 250 'x'));
  refused 73 (fun () -> insert run "shop" (String.make 251 'x') [ 1 ]);
  refused 73 (fun () -> run "shop" [ ("create", s (String.make 251 'x')) ])

let%test_unit "in the place of one that is there" =
  with_databases @@ fun run ->
  insert run "shop" "c" [ 1 ];
  insert run "other" "c" [ 7; 8; 9 ];
  ignore (run "other" [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("x", i 1) ]); ("name", s "x") ] ]) ]);
  refused 48 (fun () -> rename run "shop.c" "other.c");
  check_docs "nothing was moved" [ 1 ] (found run "shop" "c");
  ignore (rename run "shop.c" "other.c" ~more:[ ("dropTarget", yes) ]);
  check_docs "only the new" [ 1 ] (found run "other" "c");
  is "and nothing of the old" "cursor.firstBatch.1" Bson.Null (run "other" [ ("listIndexes", s "c") ]);
  check "nor a temporary one" (names run "other" = [ s "c" ])

let%test_unit "what a collection is goes with it" =
  with_databases @@ fun run ->
  ignore (run "shop" [ ("create", s "log"); ("capped", yes); ("size", i 4096); ("max", i 2) ]);
  insert run "shop" "log" [ 1; 2; 3 ];
  ignore (rename run "shop.log" "other.log");
  insert run "other" "log" [ 4 ];
  check_docs "it holds two" [ 3; 4 ] (found run "other" "log");
  ignore (run "shop" [ ("create", s "strict"); ("validator", d [ ("a", d [ ("$exists", yes) ]) ]) ]);
  ignore (run "shop" [ ("insert", s "strict"); ("documents", l [ d [ ("_id", i 1) ] ]); ("bypassDocumentValidation", yes) ]);
  ignore (rename run "shop.strict" "other.strict");
  check_docs "also what does not fit" [ 1 ] (found run "other" "strict");
  is "which is refused" "writeErrors.0.code" (i 121) (run "other" [ ("insert", s "strict"); ("documents", l [ d [ ("_id", i 2) ] ]) ]);
  ignore (run "shop" [ ("create", s "view"); ("viewOn", s "x"); ("pipeline", l []) ]);
  refused 166 (fun () -> rename run "shop.view" "other.view")

let%test_unit "two that go opposite ways" =
  with_databases @@ fun run ->
  insert run "one" "a" [ 1 ];
  insert run "two" "b" [ 2 ];
  Eio.Fiber.both (fun () -> ignore (rename run "one.a" "two.a")) (fun () -> ignore (rename run "two.b" "one.b"));
  check_docs "the one" [ 1 ] (found run "two" "a");
  check_docs "the other" [ 2 ] (found run "one" "b")

let files dir db = Sys.file_exists (Filename.concat (Filename.concat dir "data") db)

let%test_unit "the files of a dropped database, in a program that has other things to do" =
  let dir = directory () in
  with_server ~dir (fun server ->
      let run = Client.run (server.connect ()) ~db:"mine" and mine = Burrow.Databases.get server.databases "mine" in
      ignore (run [ ("insert", s "c"); ("documents", l [ d [ ("_id", i 1) ] ]) ]);
      ignore (run [ ("dropDatabase", i 1) ]);
      check "it can go on with its engine" (not (Burrow.Engine.is_closed mine));
      check "they stay" (files dir "mine"))

let%test_unit "one that is damaged is no hindrance for the others" =
  let dir = directory () in
  let odd = Burrow.Store.directory (Filename.concat (Filename.concat dir "data") "odd") in
  Out_channel.with_open_bin (Filename.concat odd "data.mdb") (fun file -> output_string file "this is no database");
  with_server ~dir (fun server ->
      let c = server.connect () in
      let run db command = Client.run c ~db command in
      let stream = d [ ("$changeStream", d [ ("allChangesForCluster", yes) ]) ] in
      let events = cursor (run "admin" [ ("aggregate", i 1); ("pipeline", l [ stream ]); ("cursor", d []) ]) in
      let transaction = [ ("lsid", d [ ("id", Bson.Binary { subtype = 4; data = String.make 16 '\001' }) ]); ("txnNumber", Int64 1L); ("autocommit", no) ] in
      ignore (run "shop" ([ ("insert", s "c"); ("documents", l [ d [ ("_id", i 1) ] ]); ("startTransaction", yes) ] @ transaction));
      ignore (run "admin" (("commitTransaction", i 1) :: transaction));
      ignore (run "admin" [ ("fsync", i 1) ]);
      check_docs "committed" [ 1 ] (found run "shop" "c");
      is "heard of by who watches all" "cursor.nextBatch.0.ns" (d [ ("db", s "shop"); ("coll", s "c") ]) (run "admin" [ ("getMore", events); ("collection", s "$cmd.aggregate") ]);
      let listed = get "databases" (run "admin" [ ("listDatabases", i 1); ("nameOnly", yes); ("filter", d [ ("name", d [ ("$in", l [ s "odd"; s "shop" ]) ]) ]) ]) in
      check_eq "both are listed" ~show:Bson.to_string ~equal:Bson.equal ~expected:(l [ d [ ("name", s "odd") ]; d [ ("name", s "shop") ] ]) ~got:listed;
      refused 38 (fun () -> found run "odd" "c");
      let is_told (e : Event.t) = match e.what with Unusable { db; _ } -> db = "odd" | _ -> false in
      wait_until "who runs the server is told" (fun () -> List.exists is_told !(server.events));
      (* what has expired is looked for at once then, in all of them *)
      ignore (run "admin" [ ("setParameter", i 1); ("ttlMonitorSleepSecs", i 100) ]);
      Eio_unix.sleep 0.05;
      check_docs "and the server goes on" [ 1 ] (found run "shop" "c"))

let%test_unit "what expires does so though nobody asks for it, and other databases are opened only when somebody does" =
  let dir = directory () in
  let there = Filename.concat dir "data" in
  let open_ sw = Burrow.Databases.at ~sw ~durability:No_sync there in
  Eio_main.run (fun _ ->
      Eio.Switch.run @@ fun sw ->
      let dbs = open_ sw in
      let made name = let engine = Burrow.Databases.get dbs name in (engine, Burrow.Engine.collection engine "c") in
      let old, c = made "old" and other, others = made "other" in
      Burrow.Engine.ensure_index old c ~name:"at_1" ~keys:(d [ ("at", i 1) ]) ~unique:false ~sparse:false ~expire_after:1.;
      List.iter (fun (engine, c) -> ignore (Burrow.Engine.insert engine c (d [ ("at", Bson.Date 0L) ]))) [ (old, c); (other, others) ]);
  with_server ~dir (fun server ->
      let run = Client.run (server.connect ()) ~db:"admin" in
      wait_until "it goes" (fun () ->
          (* it is looked for at once then *)
          ignore (run [ ("setParameter", i 1); ("ttlMonitorSleepSecs", i 100) ]);
          get "metrics.ttl.deletedDocuments" (run [ ("serverStatus", i 1) ]) = Int64 1L);
      check "the other one is closed" (List.map fst (Burrow.Databases.opened server.databases) = [ "old" ]))

(* Somebody else may have put another collection in its place since the client looked. *)
let%test_unit "which collection is meant, by its UUID" =
  with_client @@ fun server run ->
  let uuid name = get "cursor.firstBatch.0.info.uuid" (run [ ("listCollections", i 1); ("filter", d [ ("name", s name) ]) ]) in
  let add name = ignore (run [ ("insert", s name); ("documents", l [ d [ ("_id", s name) ] ]) ]) in
  add "a";
  let meant = ("collectionUUID", uuid "a") and find name = [ ("find", s name) ] in
  is "it is this one" "cursor.firstBatch.0._id" (s "a") (run (find "a" @ [ meant ]));
  is "or named so altogether" "cursor.firstBatch.0._id" (s "a") (run [ ("find", snd meant) ]);
  ignore (Client.run (server.connect ()) ~db:"admin" [ ("renameCollection", s "t.a"); ("to", s "t.b") ]);
  add "a";
  let other = d [ ("db", s "t"); meant; ("expectedCollection", s "a"); ("actualCollection", s "b") ] in
  let told what path answer = List.iter (fun (name, v) -> is what (path ^ name) v answer) (("code", i 361) :: Bson.fields other) in
  let c = server.connect () in
  let refused_so ?(db = "t") what cmd = told what "" (Client.ask c ~db (cmd @ [ meant ])) in
  refused_so "find" (find "a");
  refused_so "aggregate" [ ("aggregate", s "a"); ("pipeline", l []); ("cursor", d []) ];
  refused_so "createIndexes" [ ("createIndexes", s "a"); ("indexes", l [ d [ ("key", d [ ("x", i 1) ]); ("name", s "x_1") ] ]) ];
  refused_so "dropIndexes" [ ("dropIndexes", s "a"); ("index", s "*") ];
  refused_so "collMod" [ ("collMod", s "a") ];
  refused_so "drop" [ ("drop", s "a") ];
  refused_so "renameCollection" ~db:"admin" [ ("renameCollection", s "t.a"); ("to", s "t.c") ];
  let docs = l [ d [ ("_id", i 1) ]; d [ ("_id", i 2) ] ] and nothing = d [] in
  let one_by_one what cmd = let r = run (cmd @ [ ("ordered", no); meant ]) in is what "n" (i 0) r; told what "writeErrors.0." r; told what "writeErrors.1." r in
  one_by_one "insert" [ ("insert", s "a"); ("documents", docs) ];
  one_by_one "update" [ ("update", s "a"); ("updates", l (List.init 2 (fun _ -> d [ ("q", nothing); ("u", d [ ("$set", d [ ("x", i 1) ]) ]) ]))) ];
  one_by_one "delete" [ ("delete", s "a"); ("deletes", l (List.init 2 (fun _ -> d [ ("q", nothing); ("limit", i 0) ]))) ];
  let insert id into = d [ ("insert", i into); ("document", d [ ("_id", i id) ]) ] in
  let bulk =
    Client.run c ~db:"admin"
      [ ("bulkWrite", i 1); ("ops", l [ insert 1 0; insert 2 1 ]); ("nsInfo", l [ d [ ("ns", s "t.a"); meant ]; d [ ("ns", s "t.b"); meant ] ]); ("ordered", no) ]
  in
  told "bulkWrite" "cursor.firstBatch.0." bulk;
  is "and only there" "nInserted" (i 1) bulk;
  check_eq "nothing was written" ~show:Bson.to_string ~equal:Bson.equal ~expected:(l [ s "a" ]) ~got:(ids (run (find "a")));
  let nobody = ("collectionUUID", Bson.Binary { subtype = 4; data = String.make 16 '\001' }) and in_all = [ ("aggregate", i 1); ("pipeline", l [ d [ ("$documents", l []) ] ]); ("cursor", d []) ] in
  is "of none" "writeErrors.0.actualCollection" Null (run [ ("insert", s "a"); ("documents", docs); nobody ]);
  refused 26 (fun () -> run [ ("find", snd nobody) ]);
  refused 73 (fun () -> run [ ("drop", snd nobody) ]);
  refused 14 (fun () -> run (find "a" @ [ ("collectionUUID", i 1) ]));
  refused 207 (fun () -> run (find "a" @ [ ("collectionUUID", Bson.Binary { subtype = 4; data = "x" }) ]));
  refused 40415 (fun () -> run [ ("count", s "a"); meant ]);
  refused 4928901 (fun () -> run (in_all @ [ meant ]));
  refused 4928900 (fun () -> run [ ("aggregate", s "a"); ("pipeline", l [ d [ ("$changeStream", nothing) ] ]); ("cursor", d []); meant ]);
  refused 323 (fun () -> run (find "a" @ [ meant; ("apiVersion", s "1"); ("apiStrict", yes) ]))
