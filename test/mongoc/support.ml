(* A server to test against, or the test is skipped. *)

module Mongod = Burrow_mongoc.Mongod
module Server = Burrow_mongoc.Server

let () = Burrow_mongoc.install ()
let need_mongod () = if Mongod.find () = None then Hunt_unit.skip "needs mongod"

let on_replica_set f =
  need_mongod ();
  Eio_main.run @@ fun env ->
  Server.with_ephemeral ~env @@ fun server ->
  Eio.Switch.run @@ fun sw -> f ~env ~sw (Server.uri_of server)

module Mongo = struct
  include Burrow_db

  let connect uri = uri
  let collection ~sw uri ~db ~name = collection (connect_to ~sw (Url.Mongo { uri; db })) name
end

let serve ~sw ~env ?users ?tls ?audit () =
  let dir = Filename.temp_dir "burrow" "" in
  let net = Eio.Stdenv.net env in
  let port =
    Eio.Switch.run @@ fun sw ->
    match Eio.Net.listening_addr (Eio.Net.listen ~sw ~backlog:1 net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))) with
    | `Tcp (_, port) -> port
    | `Unix _ -> assert false
  in
  Burrow_server.serve ~sw ~net ~addr:(`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) ?users ?tls ?audit
    (Burrow.Databases.at ~sw ~durability:No_sync dir);
  port
