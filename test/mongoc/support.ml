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

(* one server for all tests of a program, each with a database of its own. It can be told to fail *)
let server = lazy (Mongod.start ~arguments:[ "--setParameter"; "enableTestCommands=1" ] ())
let databases = ref 0

type here = { env : Eio_unix.Stdenv.base; sw : Eio.Switch.t; uri : string; name : string; db : Burrow_db.t; admin : (string * Bson.t) list -> Bson.t }

let within ?(seconds = 30.) f =
  Eio_main.run @@ fun env ->
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) seconds @@ fun () -> f env

let on_server ?seconds f =
  need_mongod ();
  let server = Lazy.force server in
  incr databases;
  let name = Printf.sprintf "t%d" !databases in
  let uri = Mongod.uri ~db:name server in
  within ?seconds @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let client = Client.connect ~sw uri in
  f { env; sw; uri; name; db = Burrow_db.connect ~sw uri; admin = Client.run client ~db:"admin" }

let d = Bson.doc
let i = Bson.int
let s = Bson.str
let set fields = d [ ("$set", d fields) ]
let refused n f = check_raises (Printf.sprintf "refused with %d" n) (function Query.Refused.Refused (m, _) -> m = n | _ -> false) f

(* changes arrive over the network *)
let settle ?(seconds = 5.) until =
  let late = Unix.gettimeofday () +. seconds in
  while not (until ()) && Unix.gettimeofday () < late do Eio_unix.sleep 0.005 done
