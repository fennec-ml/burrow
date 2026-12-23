open Burrow
open Query

type place = { tx : Engine.session; running : Running.t; made : Made.t; now : Bson.t }
type statement = { again : place -> Answer.t; what : Made.t; at : Bson.t; answered : Digest.t }
type ground = Nowhere | Snapshot of Engine.session | Writer of Engine.session

type way = {
  name : string;
  engine : Engine.t;
  patience : unit -> float;
  gate : Eio.Mutex.t;
  at_gate : int Atomic.t;
  mutable readers : t list; (* with a snapshot of this database *)
}

and t = {
  began : float;
  mutable way : way option; (* the first statement says which *)
  mutable ground : ground;
  mutable moment : int; (* the state of the database for which the answers so far are right *)
  mutable writes : bool;
  mutable statements : statement list; (* the last first *)
  mutable size : int; (* the bytes that they take *)
  mutable heavy : bool; (* they were too many to be kept *)
  mutable busy : Running.t option;
  mutable last : float; (* when it was last answered *)
  mutable slow : bool; (* its client takes time between statements *)
  mutable since : float; (* when it got the writer *)
  mutable replay : float; (* how long it last took to do all again *)
  mutable over : bool;
}

(* ---- the way to the writer ---------------------------------------------------------------------------

   A database has one writer, which the program needs too. The transactions of clients queue at a gate of their own, so that
   never more than one of them is before the program. *)

let way ~patience name engine = { name; engine; patience; gate = Eio.Mutex.create (); at_gate = Atomic.make 0; readers = [] }
let wanted way = Atomic.get way.at_gate > 0 || Engine.others_wait way.engine

let enter way =
  Atomic.incr way.at_gate;
  Fun.protect (fun () -> Eio.Mutex.lock way.gate) ~finally:(fun () -> Atomic.decr way.at_gate);
  match Engine.begin_txn way.engine with
  | tx -> tx
  | exception e -> Eio.Mutex.unlock way.gate; raise e

(* ---- a transaction ------------------------------------------------------------------------------------ *)

let start () =
  let now = Unix.gettimeofday () in
  { began = now; way = None; ground = Nowhere; moment = -1; writes = false; statements = []; size = 0; heavy = false; busy = None; last = now; slow = false;
    since = now; replay = 0.; over = false }

let is_over t = t.over
let began t = t.began

(* The bytes that all transactions together keep. *)
let kept = Atomic.make 0
let most = 64 * 1024 * 1024
let most_in_all = 256 * 1024 * 1024

let forget t =
  ignore (Atomic.fetch_and_add kept (-t.size));
  t.size <- 0;
  t.statements <- []

let give_back way tx = Fun.protect (fun () -> Engine.abort_txn way.engine tx) ~finally:(fun () -> Eio.Mutex.unlock way.gate)

let leave t =
  let ground = t.ground in
  t.ground <- Nowhere;
  match (ground, t.way) with
  | Snapshot tx, Some way ->
    way.readers <- List.filter (( != ) t) way.readers;
    Engine.abort_txn way.engine tx
  | Writer tx, Some way -> t.moment <- -1; give_back way tx
  | _ -> ()

let finish t =
  t.over <- true;
  forget t;
  leave t

(* ---- making room ------------------------------------------------------------------------------------------

   While others wait, a client that thinks has the writer for some milliseconds only. Then the transaction is set aside: what
   it wrote is taken back, and done again before its next statement. That is right as long as the answers are the same as
   before; if others have changed something that it saw, it has to begin anew, which MongoDB calls a write conflict. *)

let thinks = 0.005
let share t = Float.max 0.25 (4. *. t.replay)

(* one that cannot be done again is given more, and ends then *)
let thinks_heavy = 0.1

let make_room t = if t.heavy then finish t else leave t

let rec watch t way tx =
  Eio_unix.sleep thinks;
  match t.ground with
  | Writer tx' when tx' == tx ->
    let now = Unix.gettimeofday () in
    let idle = now -. t.last > (if t.heavy then thinks_heavy else thinks) in
    if t.busy = None && wanted way && (idle || now -. t.since > share t) then make_room t else watch t way tx
  | _ -> ()

(* [ground] says whether it was got, however the race between the two fibers ended *)
let take_writer ~sw t way =
  Eio.Fiber.first (fun () -> t.ground <- Writer (enter way)) (fun () -> Eio_unix.sleep (way.patience ()));
  match t.ground with
  | Writer tx ->
    t.since <- Unix.gettimeofday ();
    Turns.alone (fun () -> Eio.Fiber.fork_daemon ~sw (fun () -> Hearer.contained (watch t way) tx; `Stop_daemon));
    tx
  | _ -> Answer.conflict "others have been writing for too long. Please retry your operation or multi-document transaction."

(* A database has places for 1024 who read, and others need some, too. So the one whose client has been silent for the longest time gives
   his up, and is given another snapshot when he goes on. *)
let most_readers = 500

let silent_for_longest way =
  match List.filter (fun t -> t.busy = None) way.readers with
  | [] -> None
  | t :: rest -> Some (List.fold_left (fun t other -> if other.last < t.last then other else t) t rest)

let take_snapshot t way =
  if List.compare_length_with way.readers most_readers >= 0 then Option.iter make_room (silent_for_longest way);
  let tx = Engine.begin_txn ~snapshot:true way.engine in
  t.ground <- Snapshot tx;
  way.readers <- t :: way.readers;
  tx

let digest answer = Digest.string (Frame.whole answer)

let do_again t tx running =
  let start = Unix.gettimeofday () in
  let same s =
    Made.rewind s.what;
    match s.again { tx; running; made = s.what; now = s.at } with
    | answer -> Fun.protect ~finally:(fun () -> Answer.give_back answer) (fun () -> Digest.equal (digest answer) s.answered)
    | exception (Refused.Refused _ | Answer.Failed _) -> Running.check running; false
  in
  if t.heavy || not (List.for_all same (List.rev t.statements)) then
    Answer.conflict "Write conflict: what the transaction has seen has changed. Please retry your operation or multi-document transaction.";
  t.replay <- Unix.gettimeofday () -. start

let ground ~sw t way running =
  match t.ground with
  | Writer tx -> tx
  | Snapshot tx when not t.writes -> tx
  | Snapshot _ | Nowhere ->
    leave t;
    let tx = if t.writes then take_writer ~sw t way else take_snapshot t way in
    let moment = Engine.moment tx in
    if moment <> t.moment then do_again t tx running;
    t.moment <- moment;
    tx

(* ---- statements ------------------------------------------------------------------------------------------------ *)

let keep t ~size statement =
  let size = size + 200 in
  if not t.heavy then begin
    t.size <- t.size + size;
    t.statements <- statement :: t.statements;
    if Atomic.fetch_and_add kept size + size > most_in_all || t.size > most then begin forget t; t.heavy <- true end
  end

let on t way =
  match t.way with
  | None -> t.way <- Some way
  | Some first when first == way -> ()
  | Some first -> Refused.refuse 263 "a transaction of Burrow stays within one database, and this one is in '%s'" first.name

let run ~sw t way running ~writes ~size again =
  let now = Unix.gettimeofday () in
  t.slow <- t.last > t.began && now -. t.last > thinks;
  t.busy <- Some running;
  t.writes <- t.writes || writes;
  let made = Made.start () and at = Answer.now () in
  (* a snapshot ends when a collection or an index comes or goes, and then there is another *)
  let rec go tries =
    let tx = ground ~sw t way running in
    match again { tx; running; made; now = at } with
    | answer -> answer
    | exception Refused.Refused (246, _) when tries > 0 -> leave t; Made.rewind made; go (tries - 1)
  in
  match on t way; go 10 with
  | answer ->
    t.busy <- None;
    t.last <- Unix.gettimeofday ();
    if Answer.has_errors answer then finish t
    else begin
      keep t ~size { again; what = made; at; answered = digest answer };
      match t.ground with
      | Writer _ when wanted way && (not t.heavy) && (t.slow || t.last -. t.since > share t) -> make_room t
      | _ -> ()
    end;
    answer
  | exception e -> t.busy <- None; finish t; raise e

let commit ~sw t running ~by ~note =
  t.busy <- Some running;
  Fun.protect
    ~finally:(fun () -> t.busy <- None; finish t)
    (fun () ->
      match t.way with
      | Some way when t.writes ->
        let tx = ground ~sw t way running in
        note way.engine tx;
        t.ground <- Nowhere;
        Fun.protect (fun () -> Engine.commit_txn way.engine ~by tx) ~finally:(fun () -> Eio.Mutex.unlock way.gate)
      | _ -> ())

let abort t why =
  match t.busy with
  | Some running -> Running.end_ running 290 why
  | None -> finish t

let where t = t.way
