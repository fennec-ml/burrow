open Effect.Deep
open Eio.Private.Effects

type _ Effect.t += Go : (unit -> unit -> unit) -> bool Effect.t

(* ---- how many there are ------------------------------------------------------------------------------------- *)

let most = Atomic.make 0
let use n = Atomic.set most n
let there = Atomic.make 0

let rec enter () =
  let n = Atomic.get there in
  n < Atomic.get most && (Atomic.compare_and_set there n (n + 1) || enter ())

let go ?(leave = fun () -> ignore) () = Atomic.get most > 0 && match Effect.perform (Go leave) with goes -> goes | exception Effect.Unhandled (Go _) -> false

(* ---- one piece of work -------------------------------------------------------------------------------------------- *)

type work = { context : Eio.Private.Fiber_context.t; mutable is_away : bool; mutable leave : unit -> unit -> unit; cancelled : exn option Atomic.t }

(* where it stops because it has to go on in the other place *)
type 'a step = Done of 'a | Raised of exn * Printexc.raw_backtrace | Away of (unit -> 'a step) | Back of (unit -> 'a step)

(* The handler goes along with the work, and so all that it asks for comes here wherever it is. *)
let start (type a) work (f : unit -> a) =
  let back next = let come = work.leave () in Back (fun () -> come (); next ()) in
  let effc : type b. b Effect.t -> ((b, a step) continuation -> a step) option = function
    | Go leave when not work.is_away -> Some (fun k -> if enter () then begin work.leave <- leave; Away (fun () -> continue k true) end else continue k false)
    | Go _ -> Some (fun k -> match Atomic.get work.cancelled with None -> continue k true | Some e -> back (fun () -> discontinue k e))
    | Get_context when work.is_away -> Some (fun k -> continue k work.context)
    | other when work.is_away -> Some (fun k -> back (fun () -> match Effect.perform other with v -> continue k v | exception e -> discontinue k e))
    | _ -> None
  in
  let ended step = if work.is_away then back (Fun.const step) else step in
  match_with f () { retc = (fun v -> ended (Done v)); exnc = (fun e -> ended (Raised (e, Printexc.get_raw_backtrace ()))); effc }

(* It is not left alone when this fiber is cancelled, for it uses what belongs to this fiber. *)
let away work go_on =
  let step, tell = Eio.Promise.create () in
  let leave () = Atomic.decr there in
  let run () = let step = go_on () in leave (); Eio.Promise.resolve tell step in
  work.is_away <- true;
  let step =
    match Domain.spawn run with
    | exception Failure _ -> leave (); work.is_away <- false; go_on ()
    | (_ : unit Domain.t) -> (
      try Eio.Promise.await step
      with Eio.Cancel.Cancelled _ as e -> Atomic.set work.cancelled (Some e); Eio.Cancel.protect (fun () -> Eio.Promise.await step))
  in
  work.is_away <- false;
  step

let rec finish work = function
  | Done v -> v
  | Raised (e, trace) -> Printexc.raise_with_backtrace e trace
  | Away go_on -> finish work (away work go_on)
  | Back go_on -> finish work (go_on ())

let able f =
  if Atomic.get most = 0 then f ()
  else
    match Effect.perform Get_context with
    | context -> let work = { context; is_away = false; leave = (fun () -> ignore); cancelled = Atomic.make None } in finish work (start work f)
    | exception Effect.Unhandled Get_context -> f ()
