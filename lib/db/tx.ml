type local = { db : Burrow.Engine.t; txn : Burrow.Engine.session }
type remote = { database : Driver.database; session : Driver.session }

type t = {
  mutable touched : (Minimongo.t * Minimongo.snapshot) list;
  mutable engine : local option;
  mutable remote : remote option;
  mutable on_commit : (unit -> unit) list; (* newest first *)
  mutable over : bool;
  mutable outside : string list; (* done on the server for this transaction, but not in it *)
}

let key : t Eio.Fiber.key = Eio.Fiber.create_key ()

(* outside a scheduler, as in a plain unit test, there are no fibers to tell apart *)
let plain : t option ref = ref None

let bound () =
  match Eio.Fiber.get key with
  | tx -> (`Scheduled, tx)
  | exception Stdlib.Effect.Unhandled _ -> (`Plain, !plain)

(* a fiber forked inside a transaction inherits it, and may outlive it *)
let current () = match bound () with _, Some tx when not tx.over -> Some tx | _ -> None

let touch tx coll =
  if not (List.exists (fun (c, _) -> c == coll) tx.touched) then tx.touched <- (coll, Minimongo.tx_snapshot coll) :: tx.touched

let one_database () = failwith "a transaction works on one database, and this one already has another open"

let in_engine tx engine =
  match tx.engine with
  | Some e when e.db == engine -> e.txn
  | Some _ -> one_database ()
  | None ->
    let txn = Burrow.Engine.begin_txn engine in
    tx.engine <- Some { db = engine; txn };
    txn

let in_remote tx (database : Driver.database) =
  match tx.remote with
  | Some r when r.database == database -> r.session.raw
  | Some _ -> one_database ()
  | None ->
    let session = database.begin_ () in
    tx.remote <- Some { database; session };
    session.raw

let rollback tx =
  let engine = tx.engine and remote = tx.remote in
  tx.over <- true;
  Fun.protect
    ~finally:(fun () -> List.iter (fun (coll, snapshot) -> Minimongo.tx_restore coll snapshot) tx.touched)
    (fun () ->
      Option.iter (fun e -> Burrow.Engine.abort_txn e.db e.txn) engine;
      Option.iter (fun r -> r.session.abort ()) remote)

let commit tx =
  (* taken out first: what failed to commit is gone, and must not be aborted again *)
  let engine = tx.engine and remote = tx.remote in
  tx.engine <- None;
  Option.iter (fun e -> Burrow.Engine.commit_txn e.db e.txn) engine;
  tx.remote <- None;
  Option.iter (fun r -> r.session.commit ()) remote;
  tx.over <- true

(* A server makes no index in a transaction and lets nobody else make one meanwhile where the transaction has been. So it is
   given up, the index made, and the transaction begins again. *)
let outside tx what f =
  if not (List.mem what tx.outside) then begin
    let remote = tx.remote in
    tx.remote <- None;
    Option.iter (fun r -> r.session.abort ()) remote;
    f ();
    tx.outside <- what :: tx.outside;
    raise (Driver.Try_again (Failure ("a transaction waited too long for " ^ what)))
  end

let on_commit f = match current () with Some tx -> tx.on_commit <- f :: tx.on_commit | None -> f ()
let one_at_a_time = Eio.Mutex.create ()

let after f = try f () with (Stack_overflow | Out_of_memory | Eio.Cancel.Cancelled _) as e -> raise e | _ -> ()

(* for a transaction that others on the server keep getting in the way of; what the drivers of MongoDB do is similar *)
let patience = 60.

let run f =
  match current () with
  | Some _ -> f ()
  | None ->
    let tx = { touched = []; engine = None; remote = None; on_commit = []; over = false; outside = [] } in
    let deadline = lazy (Unix.gettimeofday () +. patience) in
    let rec go () =
      match
        let v = f () in
        commit tx;
        v
      with
      | v -> v
      | exception e -> (
        let trace = Printexc.get_raw_backtrace () in
        rollback tx;
        match e with
        | Driver.Try_again _ when Unix.gettimeofday () < Lazy.force deadline ->
          Eio_unix.sleep (Random.float 0.01);
          tx.touched <- []; tx.engine <- None; tx.remote <- None; tx.on_commit <- []; tx.over <- false;
          go ()
        | Driver.Try_again e | e -> Printexc.raise_with_backtrace e trace)
    in
    let v =
      match bound () with
      (* not use_rw: that one breaks the mutex when a transaction raises, which is an ordinary way to end *)
      | `Scheduled, _ -> Eio.Mutex.use_ro one_at_a_time (fun () -> Eio.Fiber.with_binding key tx go)
      | `Plain, _ ->
        plain := Some tx;
        Fun.protect go ~finally:(fun () -> plain := None)
    in
    List.iter after (List.rev tx.on_commit);
    v
