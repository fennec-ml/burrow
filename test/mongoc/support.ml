include Hunt_unit
module Client = Burrow_mongoc.Client
module Mongod = Burrow_mongoc.Mongod

let () = Burrow_mongoc.install ()

(* where opam builds packages on macOS there are no ports *)
let may_listen () =
  let s = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close s) (fun () ->
      match Unix.bind s (ADDR_INET (Unix.inet_addr_loopback, 0)) with () -> true | exception Unix.Unix_error (EPERM, _, _) -> false)

let need_ports () = if Sys.getenv_opt "OPAM_PACKAGE_NAME" <> None && not (may_listen ()) then skip "needs a port"
let need_mongod () = if Mongod.find () = None then skip "needs mongod" else need_ports ()

(* One server for all tests of a program, each with a database of its own. It can be told to fail. The program waits for its end, so that nobody writes into
   the folder of the tests any more when that is removed. *)
let server =
  lazy
    (let server = Mongod.start ~arguments:[ "--setParameter"; "enableTestCommands=1" ] () in
     at_exit (fun () -> Mongod.stop server);
     server)

let databases = ref 0

type here = { env : Eio_unix.Stdenv.base; sw : Eio.Switch.t; uri : string; name : string; db : Burrow_db.t; client : Client.t; admin : (string * Bson.t) list -> Bson.t }

(* longer than a busy machine takes to start a mongod or two *)
let within ?(seconds = 120.) f =
  Eio_main.run @@ fun env ->
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) seconds @@ fun () -> f env

let connected env uri name f =
  Eio.Switch.run @@ fun sw ->
  let client = Client.connect ~sw uri in
  f { env; sw; uri; name; db = Burrow_db.connect ~sw uri; client; admin = Client.run client ~db:"admin" }

let on_server ?seconds f =
  need_mongod ();
  let server = Lazy.force server in
  incr databases;
  let name = Printf.sprintf "t%d" !databases in
  within ?seconds @@ fun env -> connected env (Mongod.uri ~db:name server) name f

let free_port env =
  Eio.Switch.run @@ fun sw ->
  match Eio.Net.listening_addr (Eio.Net.listen ~sw ~backlog:1 (Eio.Stdenv.net env) (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))) with
  | `Tcp (_, port) -> port
  | `Unix _ -> 0

let directory ~sw =
  let dir = Filename.temp_dir "burrow" "" in
  Eio.Switch.on_release sw (fun () -> ignore (Sys.command ("rm -r " ^ Filename.quote dir)));
  dir

(* a Burrow with an endpoint, on the port that this returns *)
let serve ~env ~sw ?users ?tls ?replica_set ?test_commands () =
  let port = free_port env in
  Burrow_server.serve ~sw ~net:(Eio.Stdenv.net env) ~addr:(`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) ?users ?tls ?replica_set ?test_commands
    (Burrow.Databases.at ~sw ~durability:No_sync (directory ~sw));
  port

(* what a program goes through is the same with a server of ours and with MongoDB's, where there is one *)
let on_both ?seconds f =
  need_ports ();
  within ?seconds (fun env ->
      Eio.Switch.run @@ fun sw ->
      let port = serve ~env ~sw ~replica_set:(Burrow_server.replica_set "one") ~test_commands:true () in
      (* the clients go first *)
      connected env (Printf.sprintf "mongodb://127.0.0.1:%d/t?directConnection=true" port) "t" f);
  if Mongod.find () <> None then on_server ?seconds f

let d = Bson.doc
let i = Bson.int
let s = Bson.str
let set fields = d [ ("$set", d fields) ]
let refused n f = check_raises (Printf.sprintf "refused with %d" n) (function Query.Refused.Refused (m, _) -> m = n | _ -> false) f

let rec wait pid = try ignore (Unix.waitpid [] pid) with Unix.Unix_error (EINTR, _, _) -> wait pid

(* changes arrive over the network *)
let settle until =
  let late = Unix.gettimeofday () +. 60. in
  while not (until ()) && Unix.gettimeofday () < late do Eio_unix.sleep 0.005 done
