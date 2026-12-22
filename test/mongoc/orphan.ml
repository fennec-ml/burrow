(* starts a server, says where, and waits to be killed *)
let () =
  let server = Burrow_mongoc.Mongod.start () in
  print_endline (Burrow_mongoc.Mongod.uri server);
  Unix.sleep 60
