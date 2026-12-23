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

let () = exit (run ())
