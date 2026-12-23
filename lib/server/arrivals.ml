external queue : unit -> Unix.file_descr = "burrow_arrivals_queue"
external expect : Unix.file_descr -> Unix.file_descr -> int -> unit = "burrow_arrivals_expect"
external take : Unix.file_descr -> int array -> int = "burrow_arrivals_take" [@@noalloc]
external number : Unix.file_descr -> int = "%identity"

type t = {
  alone : bool; (* nothing else is done in this domain than what clients ask for *)
  queue : Unix.file_descr;
  queued : (int, unit Eio.Promise.u) Hashtbl.t;
  mutable tickets : int; (* so many were given out for the queue *)
  mutable latest : Eio.Cancel.t option; (* who waits, and not in the queue *)
  mutable last : int; (* who waited last, *)
  mutable times : int; (* how often before that with nobody in between, *)
  mutable quick : bool; (* and whether that was for a moment only *)
  mutable round : float; (* when others could go on last *)
}

let at_once = 64

let nobody = -1

let rec look_after t found =
  Eio_unix.await_readable t.queue;
  (* whoever goes on now would have to wait while another one is listened to alone *)
  t.last <- nobody;
  for k = 0 to take t.queue found - 1 do Option.iter (fun arrived -> Eio.Promise.resolve arrived ()) (Hashtbl.find_opt t.queued found.(k)) done;
  look_after t found

let make ~sw ~alone =
  let t = { alone; queue = queue (); queued = Hashtbl.create 64; tickets = 0; latest = None; last = nobody; times = 0; quick = false; round = 0. } in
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
let await_with_others t fd = if not (is_low fd && await_as_latest t fd) then await_in_queue t fd

(* A program that asks one thing after the other says the next in some microseconds. But Eio, before it lets the fiber go on whose file is ready, asks the
   system once more, and on a Mac that gives the processor to somebody else when there is nothing: half of the time of a small command. So for a moment
   nobody is asked but this one and the queue, and others can go on after a thousandth of a second at the latest. Of many who ask at the same time none
   gets that far: they do better if several are there when Eio has looked. *)
let often = 8
let moment = 0.0002
let round = 0.001

let says_more t fd =
  match Unix.select [ fd; t.queue ] [] [] moment with
  | [ one ], _, _ -> one = fd
  | _ -> false
  | exception Unix.Unix_error (EINTR, _, _) -> false

let await t fd =
  if not t.alone then await_with_others t fd
  else begin
    let began = Unix.gettimeofday () in
    let goes_on = t.quick && t.times >= often && t.last = number fd && began -. t.round < round && is_low fd && is_low t.queue in
    if not (goes_on && says_more t fd) then begin await_with_others t fd; t.round <- Unix.gettimeofday () end;
    t.times <- (if t.last = number fd then t.times + 1 else 0);
    t.last <- number fd;
    t.quick <- Unix.gettimeofday () -. began < moment
  end
