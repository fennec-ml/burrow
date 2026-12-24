(* starts a server, which is all that it takes to reach one, says where, and waits to be killed *)
let () =
  let server = Burrow_mongoc.Mongod.start () in
  (Eio_main.run @@ fun _ ->
   Eio.Switch.run @@ fun sw ->
   let db = Burrow_db.connect ~sw (Burrow_mongoc.Mongod.uri server) in
   ignore (Burrow_db.count (Burrow_db.collection db "c") (Burrow_core.Bson.doc [])));
  print_endline (Burrow_mongoc.Mongod.uri server);
  Unix.sleep 60
