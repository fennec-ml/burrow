type t = { store : Store.t; listeners : int Atomic.t; wanted : Eio.Condition.t; stop : unit Eio.Promise.u }

(* One who is killed between his commit and the bell does not ring it any more. *)
let at_the_latest = 10.

let wanted t = Eio.Condition.loop_no_mutex t.wanted (fun () -> if Atomic.get t.listeners > 0 then Some () else None)

(* Whoever rings does so once for each time that somebody has said that he listens. *)
let rec hear t bell ~heard =
  wanted t;
  Store.listen t.store;
  heard ();
  Eio.Fiber.first (fun () -> Eio_unix.await_readable bell; Burrow_lmdb.heard bell) (fun () -> Eio_unix.sleep at_the_latest);
  hear t bell ~heard

let make ~sw store ~heard =
  let stopped, stop = Eio.Promise.create () in
  let t = { store; listeners = Atomic.make 0; wanted = Eio.Condition.create (); stop } in
  let listening () =
    wanted t;
    let bell = Store.bell store in
    Fun.protect ~finally:(fun () -> Unix.close bell) (fun () -> hear t bell ~heard)
  in
  Turns.alone (fun () -> Eio.Fiber.fork_daemon ~sw (fun () -> Eio.Fiber.first (fun () -> Eio.Promise.await stopped) listening; `Stop_daemon));
  t

let listen t =
  if Atomic.fetch_and_add t.listeners 1 = 0 then Eio.Condition.broadcast t.wanted;
  Store.listen t.store

let leave t = Atomic.decr t.listeners
let waiting t f = listen t; Fun.protect f ~finally:(fun () -> leave t)
let stop t = ignore (Eio.Promise.try_resolve t.stop ())
