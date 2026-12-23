external queue : unit -> Unix.file_descr = "burrow_arrivals_queue"
external expect : Unix.file_descr -> Unix.file_descr -> int -> unit = "burrow_arrivals_expect"
external take : Unix.file_descr -> int array -> int = "burrow_arrivals_take" [@@noalloc]
external number : Unix.file_descr -> int = "%identity"

type t = {
  queue : Unix.file_descr;
  queued : (int, unit Eio.Promise.u) Hashtbl.t;
  mutable tickets : int; (* so many were given out for the queue *)
  mutable latest : Eio.Cancel.t option; (* who waits, and not in the queue *)
}

let at_once = 64

let rec look_after t found =
  Eio_unix.await_readable t.queue;
  for k = 0 to take t.queue found - 1 do Option.iter (fun arrived -> Eio.Promise.resolve arrived ()) (Hashtbl.find_opt t.queued found.(k)) done;
  look_after t found

let make ~sw =
  let t = { queue = queue (); queued = Hashtbl.create 64; tickets = 0; latest = None } in
  Eio.Switch.on_release sw (fun () -> Unix.close t.queue);
  Eio.Fiber.fork_daemon ~sw (fun () -> look_after t (Array.make at_once 0));
  t

let await_in_queue t fd =
  let come, arrived = Eio.Promise.create () and ticket = t.tickets + 1 in
  t.tickets <- ticket;
  Hashtbl.replace t.queued ticket arrived;
  Fun.protect ~finally:(fun () -> Hashtbl.remove t.queued ticket) (fun () -> expect t.queue fd ticket; Eio.Promise.await come)

exception Give_way

(* [false] if somebody else has begun to wait in the meantime *)
let await_as_latest t fd =
  Option.iter (fun before -> t.latest <- None; Eio.Cancel.cancel before Give_way) t.latest;
  let mine = ref None in
  let done_ () = if t.latest == !mine then t.latest <- None in
  match Eio.Cancel.sub (fun me -> mine := Some me; t.latest <- !mine; Eio_unix.await_readable fd) with
  | () -> done_ (); true
  | exception Eio.Cancel.Cancelled Give_way -> false
  | exception e -> done_ (); raise e

(* Eio looks at every number up to the highest that somebody waits for. *)
let is_low fd = number fd < 128

(* Who was served last is the first to say something again, as a rule, and the way through the queue is longer. *)
let await t fd = if not (is_low fd && await_as_latest t fd) then await_in_queue t fd
