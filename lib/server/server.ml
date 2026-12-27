open Burrow
open Query

type t = {
  sw : Eio.Switch.t;
  databases : Databases.t;
  read_only : bool;
  max_message_bytes : int;
  most_connections : int;
  started : float;
  accounts : Accounts.t;
  tuning : Tuning.t;
  secret : string;
  replica_set : Replica_set.t option;
  mutable defaults : Defaults.t;
  topology : Bson.t;
  failing : Failing.t option;
  program : Program.t option;
  peers : (int, Peer.t) Hashtbl.t;
  cursors : Cursors.t;
  sessions : Session.all;
  snapshots : Snapshots.t;
  transactions : Transaction.all;
  counts : Counts.t;
  metrics : Metrics.t;
  uses : Index_uses.t;
  profiles : Profiles.t;
  listeners : Listeners.t;
  arrivals : Arrivals.t;
  frozen : Frozen.t;
  sweeping : Sweeping.t;
  mutable top : Top.t option;
  ending : unit Eio.Promise.t;
  end_ : unit Eio.Promise.u;
}

let make ~sw ~read_only ~max_message_bytes ~most_connections ~accounts ~tuning ~profiling ?replica_set ?log ?program ~test_commands databases =
  if replica_set <> None || log <> None then Databases.keep_logs databases ?reach:log ();
  let ending, end_ = Eio.Promise.create () in
  let topology = Bson.doc [ ("processId", Object_id (Id.object_id ())); ("counter", Int64 0L) ] in
  let transactions = Transaction.none ~bytes:tuning.Tuning.transaction_memory ~databases:(fun () -> Databases.opened databases) in
  Eio.Switch.on_release sw (Databases.whenever_opened databases (Transaction.opened transactions));
  let sweeping = Sweeping.make ~sw and started = Unix.gettimeofday () in
  { sw; databases; read_only; max_message_bytes; most_connections; started; accounts; tuning; secret = Mirage_crypto_rng.generate 32; replica_set; topology; program;
    defaults = (if replica_set = None then Defaults.none else Defaults.usual);
    failing = (if test_commands then Some (Failing.make ~topology) else None); peers = Hashtbl.create 64; sessions = Session.none ();
    snapshots = Snapshots.none (); transactions; counts = Counts.create (); metrics = Metrics.none (); uses = Index_uses.none ~since:started;
    profiles = Profiles.make ~sw ~usual:profiling databases; listeners = Listeners.make ~sw (); arrivals = Arrivals.make ~sw ~alone:(program <> None);
    cursors = Cursors.create ~leaves:(Sweeping.left sweeping) (); frozen = Frozen.none (); sweeping; top = None; ending; end_ }

(* asking for a database that does not exist does not make it *)
let find t db =
  match Databases.find t.databases db with
  | None when not (Databases.valid_name db) -> Refused.refuse 73 "Invalid database name: '%s'" db
  | found -> found

let get t db = Databases.get t.databases db

let begin_transaction t session () =
  Metrics.begun t.metrics;
  let began = Unix.gettimeofday () in
  let over ~committed =
    (if committed then Metrics.committed else Metrics.aborted) t.metrics ~since:began;
    Cursors.end_transaction t.cursors session
  in
  Transaction.start t.transactions ~over

(* Its files go, and with them the room that they took, unless there is a log that somebody may want to read, or a transaction to which it is as it was
   before. A program that has other things to do may hold the engine. *)
let dropped t db engine =
  if t.program <> None && Engine.log engine = None && Engine.states engine = 0 then ignore (Databases.remove t.databases db : bool)

let timed t =
  if t.top = None then t.top <- Some (Top.make ());
  Option.get t.top

(* ---- what ends by itself ------------------------------------------------------------------------------ *)

let end_sessions t keys =
  List.iter (fun key -> Query.Pace.step (); Session.end_ t.sessions key) keys;
  Cursors.end_sessions t.cursors (Named.among keys)

let tidy t =
  Session.expire t.sessions ~transactions_after:t.tuning.transaction_seconds;
  Cursors.expire t.cursors ~known:(fun key -> Session.find t.sessions key <> None) ~unused_ms:t.tuning.cursor_ms;
  Snapshots.expire t.snapshots ~in_use:(List.filter_map (fun (c : Cursors.cursor) -> c.snapshot) (Cursors.to_list t.cursors));
  List.iter Peer.must_go_on (List.of_seq (Hashtbl.to_seq_values t.peers))

(* What is wrong with one database keeps nobody from the others. *)
let in_each t f = List.iter (fun (db, engine) -> Hearer.contained (f db) engine) (Databases.opened t.databases)

(* Others are served meanwhile. What expires does so from now on, and who has begun another version of Burrow, or lost a disk, hears of it now, and not when
   somebody asks. One in which nothing happens by itself is not kept open for that: each takes half a megabyte and three files. *)
let look_into_all t ~unusable =
  let look db =
    (try Databases.look_into t.databases db with Refused.Refused (_, why) -> unusable ~db ~why);
    Eio.Fiber.yield ()
  in
  (* who has waited for the server to start has the first word *)
  Eio_unix.sleep 0.1;
  List.iter look (Databases.names t.databases)

(* A write that finds nothing makes a database as well. *)
let tidy_database t db engine =
  Retries.forget_old engine;
  if Engine.collection_names engine = [] then dropped t db engine

let now_and_then = 600.

(* What is to be done in so many seconds, which someone can change meanwhile. If it goes wrong, the next time is as good, and the server goes on. *)
let every t seconds f =
  let rec go () =
    Eio.Fiber.first (fun () -> Eio_unix.sleep (seconds ())) (fun () -> Eio.Condition.await_no_mutex t.tuning.changed);
    Hearer.contained f ();
    go ()
  in
  Eio.Fiber.fork_daemon ~sw:t.sw go

let look_after t ~unusable =
  Eio.Fiber.fork_daemon ~sw:t.sw (fun () -> Hearer.contained (fun () -> look_into_all t ~unusable) (); `Stop_daemon);
  every t (fun () -> Float.min 10. (float_of_int t.tuning.transaction_seconds)) (fun () -> tidy t);
  every t (fun () -> now_and_then) (fun () -> in_each t (tidy_database t));
  every t (fun () -> float_of_int t.tuning.expire_seconds) (fun () ->
      if t.tuning.expire_seconds <> Tuning.usual_expire_seconds then in_each t (fun _ -> Engine.expire));
  Eio.Switch.on_release t.sw (fun () -> Session.end_all t.sessions; Snapshots.end_all t.snapshots; Frozen.end_ t.frozen)

(* ---- the end -------------------------------------------------------------------------------------------- *)

let patience = 5.

let interrupt t running = if Eio.Promise.is_resolved t.ending then Running.end_ running 11600 "interrupted at shutdown"

let finish t =
  ignore (Eio.Promise.try_resolve t.end_ ());
  Frozen.end_ t.frozen;
  let busy () = List.filter_map (fun (p : Peer.t) -> p.doing) (List.of_seq (Hashtbl.to_seq_values t.peers)) in
  List.iter (fun (doing : Peer.doing) -> interrupt t doing.running) (busy ());
  let until = Unix.gettimeofday () +. patience in
  while busy () <> [] && Unix.gettimeofday () < until do Eio_unix.sleep 0.005 done;
  Eio.Fiber.first (fun () -> Profiles.settle t.profiles) (fun () -> Eio_unix.sleep 1.)
