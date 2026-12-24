open Burrow

type t = { turn : Eio.Mutex.t; over : Eio.Condition.t; mutable count : int; mutable held : (Engine.t * Engine.session) list }

let none () = { turn = Eio.Mutex.create (); over = Eio.Condition.create (); count = 0; held = [] }
let count t = t.count
let give_back held = List.iter (fun (engine, tx) -> Engine.abort_txn engine tx) held

(* a transaction that writes nothing keeps all others from writing *)
let hold held engine = match Engine.begin_txn engine with tx -> (engine, tx) :: held | exception e -> give_back held; raise e

let lock t engines =
  Eio.Mutex.use_ro t.turn (fun () ->
      if t.count = 0 then t.held <- List.fold_left hold [] (Engine.in_order engines);
      t.count <- t.count + 1)

let end_ t =
  let held = t.held in
  t.count <- 0;
  t.held <- [];
  give_back held;
  Eio.Condition.broadcast t.over

let unlock t =
  match t.count with
  | 0 -> false
  | 1 -> end_ t; true
  | n -> t.count <- n - 1; true

let await t = Eio.Condition.loop_no_mutex t.over (fun () -> if t.count = 0 then Some () else None)

(* nearly always there is nothing to wait for *)
let wait t running = if t.count > 0 then Running.(waiting running (fun () -> in_turn running (fun come -> await t; come ())))
