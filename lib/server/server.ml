open Burrow
open Query

type login = { user : string; credential : Scram.credential; roles : Role.t list }

type t = {
  sw : Eio.Switch.t;
  databases : Databases.t;
  read_only : bool;
  max_message_bytes : int;
  most_connections : int;
  logins : login list;
  secret : string;
  replica_set : Replica_set.t option;
  failing : Failing.t option;
  peers : (int, Peer.t) Hashtbl.t;
  cursors : Cursors.t;
  sessions : Session.all;
  ways : (string, Transaction.way) Hashtbl.t;
  counts : Counts.t;
}

let make ~sw ~read_only ~max_message_bytes ~most_connections ~logins ?replica_set ~test_commands databases =
  { sw; databases; read_only; max_message_bytes; most_connections; logins; secret = Mirage_crypto_rng.generate 32; replica_set;
    failing = (if test_commands then Some (Failing.make ()) else None); peers = Hashtbl.create 64; cursors = Cursors.create (); sessions = Session.none ();
    ways = Hashtbl.create 8; counts = Counts.create () }

(* asking for a database that does not exist does not make it *)
let find t db =
  if not (Databases.valid_name db) then Refused.refuse 73 "Invalid database name: '%s'" db;
  Databases.find t.databases db

let get t db = Databases.get t.databases db

let way t db =
  match Hashtbl.find_opt t.ways db with
  | Some way -> way
  | None ->
    let way = Transaction.way db (get t db) in
    Hashtbl.replace t.ways db way;
    way

let each_database t f = List.iter (fun db -> Option.iter f (Databases.find t.databases db)) (Databases.names t.databases)

(* ---- what ends by itself ------------------------------------------------------------------------------ *)

let end_session t key =
  Session.end_ t.sessions key;
  Cursors.end_session t.cursors key

let tidy t =
  Session.expire t.sessions;
  Cursors.expire t.cursors ~known:(fun key -> Session.find t.sessions key <> None);
  List.iter Peer.must_go_on (List.of_seq (Hashtbl.to_seq_values t.peers))

let every = 10.
let forget_retries = 60

let look_after t =
  let rec go round =
    Eio_unix.sleep every;
    tidy t;
    if round mod forget_retries = 0 then each_database t (fun e -> try Retries.forget_old e with Engine.Closed | Store.Full_disk -> ());
    go (round + 1)
  in
  Eio.Fiber.fork_daemon ~sw:t.sw (fun () -> go 1);
  Eio.Switch.on_release t.sw (fun () -> Session.end_all t.sessions)
