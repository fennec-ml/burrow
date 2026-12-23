module Tickets = Map.Make (Int)

(* The first fiber that waits reads the inbox, for all who wait: it wakes those whose answers came. When it has its own it wakes
   another one to go on reading. So nothing runs while nobody waits, and one domain does not depend on another. *)
type letter = {
  mutable here : bool;
  mutable reads : bool;
  turn : (unit Eio.Promise.t * unit Eio.Promise.u) option; (* for one who does not read from the start: when either is true *)
}

type t = {
  raw : Raw.inbox;
  lock : Mutex.t; (* two threads of a domain may each have a scheduler *)
  mutable last : int;
  mutable awaited : letter Tickets.t;
  mutable read : bool; (* somebody does *)
}

let locked t f = Mutex.protect t.lock f
let wake letter = Option.iter (fun (_, u) -> ignore (Eio.Promise.try_resolve u ())) letter.turn

let expect t =
  locked t (fun () ->
      let letter = { here = false; reads = not t.read; turn = (if t.read then Some (Eio.Promise.create ()) else None) } in
      t.read <- true;
      t.last <- t.last + 1;
      t.awaited <- Tickets.add t.last letter t.awaited;
      (t.last, letter))

let forget t ticket letter =
  locked t (fun () ->
      t.awaited <- Tickets.remove ticket t.awaited;
      if letter.reads then
        match Tickets.max_binding_opt t.awaited with
        | None -> t.read <- false
        | Some (_, next) -> next.reads <- true; wake next)

let rec sort t =
  let ticket = Raw.next t.raw in
  if ticket >= 0 then begin
    locked t (fun () ->
        (* nobody waits for the answer to a job that was dropped *)
        match Tickets.find_opt ticket t.awaited with
        | None -> ()
        | Some letter ->
          t.awaited <- Tickets.remove ticket t.awaited;
          letter.here <- true;
          wake letter);
    sort t
  end

(* [quiet] returns when the inbox is not *)
let rec wait t letter ~quiet =
  if not letter.here then begin
    if letter.reads then begin
      quiet (Raw.descriptor t.raw);
      Raw.heard t.raw;
      sort t
    end
    else Option.iter (fun (turn, _) -> Eio.Promise.await turn) letter.turn;
    wait t letter ~quiet
  end

(* One that is not used any more is for the next who needs one: an answer may still come. *)
let spare = ref [] and spares = Mutex.create ()
let give_back t = Mutex.protect spares (fun () -> spare := t :: !spare)

let get () =
  match Mutex.protect spares (fun () -> match !spare with t :: rest -> spare := rest; Some t | [] -> None) with
  | Some t -> t
  | None -> { raw = Raw.inbox (); lock = Mutex.create (); last = 0; awaited = Tickets.empty; read = false }

let mine =
  Domain.DLS.new_key (fun () ->
      let t = get () in
      Domain.at_exit (fun () -> give_back t);
      t)

let through ?(around = fun _ wait -> wait ()) t send ~quiet =
  let ticket, letter = expect t in
  match send t.raw ticket with
  | exception e -> forget t ticket letter; raise e
  | job -> (
    match around job (fun () -> wait t letter ~quiet) with
    | () -> forget t ticket letter; Raw.answer job
    | exception e -> forget t ticket letter; Raw.drop job; raise e)

let ask ?around send = through ?around (Domain.DLS.get mine) send ~quiet:Eio_unix.await_readable

let rec block_until_readable fd = try ignore (Unix.select [ fd ] [] [] (-1.)) with Unix.Unix_error (EINTR, _, _) -> block_until_readable fd

let block send =
  let t = get () in
  Fun.protect ~finally:(fun () -> give_back t) (fun () -> through t send ~quiet:block_until_readable)
