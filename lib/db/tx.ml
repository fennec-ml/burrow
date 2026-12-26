module Driver = Burrow_mongoc.Driver

exception Try_again = Burrow_mongoc.Client.Try_again

type local = { db : Burrow.Engine.t; txn : Burrow.Engine.session }
type remote = { database : Driver.database; session : Driver.session }

type t = {
  mutable drafts : (Minimongo.t * Minimongo.draft) list;
  mutable engine : local option;
  mutable remote : remote option;
  mutable on_commit : (unit -> unit) list; (* newest first *)
  mutable refused : exn option;
  mutable over : bool;
  mutable outside : string list; (* done on the server for this transaction, but not in it *)
}

let key : t Eio.Fiber.key = Eio.Fiber.create_key ()
let scheduled () = match Eio.Fiber.get key with _ -> true | exception Stdlib.Effect.Unhandled _ -> false

(* outside a scheduler, as in a plain unit test, a thread has the place of a fiber *)
let threads : (int, t) Hashtbl.t = Hashtbl.create 8
let lock = Mutex.create ()
let of_this_thread f = Mutex.protect lock (fun () -> f threads (Thread.id (Thread.self ())))

(* how many run in this process: every read and write asks for its transaction, and mostly there is none to ask for *)
let running = Atomic.make 0

(* a fiber forked inside a transaction inherits it, and may outlive it *)
let current () =
  if Atomic.get running = 0 then None
  else
    match try Eio.Fiber.get key with Stdlib.Effect.Unhandled _ -> of_this_thread Hashtbl.find_opt with
    | Some tx when not tx.over -> Some tx
    | _ -> None

let bound tx f =
  if scheduled () then Eio.Fiber.with_binding key tx f
  else begin
    of_this_thread (fun threads me -> Hashtbl.replace threads me tx);
    Fun.protect f ~finally:(fun () -> of_this_thread Hashtbl.remove)
  end

let one_database () = failwith "a transaction works on one database, and this one already has another open"

let in_memory tx coll =
  match List.assq_opt coll tx.drafts with
  | Some draft -> Minimongo.view draft
  | None ->
    let draft = Minimongo.draft coll in
    tx.drafts <- (coll, draft) :: tx.drafts;
    Minimongo.view draft

let in_engine tx engine =
  match tx.engine with
  | Some e when e.db == engine -> e.txn
  | Some _ -> one_database ()
  | None ->
    let txn = Burrow.Engine.begin_txn ~awaited:true engine in
    tx.engine <- Some { db = engine; txn };
    txn

let in_remote tx (database : Driver.database) =
  match tx.remote with
  | Some r when r.database == database -> r.session
  | Some _ -> one_database ()
  | None ->
    let session = database.begin_ () in
    tx.remote <- Some { database; session };
    session

(* A server gives a transaction up when it refuses something in it. If the function goes on all the same, it hears the reason again
   and not that its transaction is gone. *)
let step tx f =
  Option.iter raise tx.refused;
  try f () with Query.Refused.Refused _ as e -> tx.refused <- Some e; raise e

let rollback tx =
  tx.over <- true;
  Option.iter (fun e -> Burrow.Engine.abort_txn e.db e.txn) tx.engine;
  Option.iter (fun r -> Driver.abort r.session) tx.remote

let commit tx =
  Option.iter raise tx.refused;
  (* taken out first: what failed to commit is gone, and must not be aborted again *)
  let engine = tx.engine and remote = tx.remote and drafts = List.map snd tx.drafts in
  (* for others, too: a fiber that was forked in here may write while this one waits for the disk *)
  tx.over <- true;
  tx.engine <- None;
  Option.iter (fun e -> Burrow.Engine.commit_txn e.db e.txn) engine;
  tx.remote <- None;
  Option.iter (fun r -> Driver.commit r.session) remote;
  if not (Minimongo.publish drafts) then
    if Option.is_none engine && Option.is_none remote then
      raise (Try_again (Query.Refused.Refused (112, "WriteConflict: another transaction has changed the same documents")))
    else (* the rest is done and can not be taken back *) List.iter Minimongo.overwrite drafts

(* A server makes no index in a transaction and lets nobody else make one meanwhile where the transaction has been. So it is
   given up, the index made, and the transaction begins again. *)
let outside tx what f =
  if not (List.mem what tx.outside) then begin
    let remote = tx.remote in
    tx.remote <- None;
    Option.iter (fun r -> Driver.abort r.session) remote;
    f ();
    tx.outside <- what :: tx.outside;
    raise (Try_again (Failure ("a transaction waited too long for " ^ what)))
  end

let on_commit f = match current () with Some tx -> tx.on_commit <- f :: tx.on_commit | None -> f ()
let after f = try f () with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ()

(* for a transaction that others keep getting in the way of; what the drivers of MongoDB do is similar *)
let patience = 60.
let pause () = (if scheduled () then Eio_unix.sleep else Unix.sleepf) (Random.float 0.01)

let run f =
  match current () with
  | Some _ -> f ()
  | None ->
    let deadline = lazy (Unix.gettimeofday () +. patience) in
    let rec attempt outside =
      let tx = { drafts = []; engine = None; remote = None; on_commit = []; refused = None; over = false; outside } in
      match bound tx (fun () -> let v = f () in commit tx; v) with
      | v -> List.iter after (List.rev tx.on_commit); v
      | exception e -> (
        let trace = Printexc.get_raw_backtrace () in
        rollback tx;
        match e with
        | Try_again _ when Unix.gettimeofday () < Lazy.force deadline ->
          if tx.outside == outside then pause ();
          attempt tx.outside
        | Try_again e | e -> Printexc.raise_with_backtrace e trace)
    in
    Atomic.incr running;
    Fun.protect (fun () -> attempt []) ~finally:(fun () -> Atomic.decr running)
