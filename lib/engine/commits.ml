type state = { id : int; place : Oplog.place }
type news = Live.news Fanout.t list

(* The states are let go of when the observers have heard it. *)
type for_observers = { of_ : Catalog.collection; what : Live.news Seq.t; states : Snapshot.t list }
type step = { state : state; about : Catalog.collection list; news : for_observers list }

(* What has happened to a collection since a state, in one piece: up to the state [until], or to the newest one there is when its turn comes. *)
type rest = { within : Catalog.collection; was : Snapshot.t; mutable until : Snapshot.t option }

type t = {
  store : Store.t;
  catalog : Catalog.t;
  log : Oplog.t;
  bell : Bell.t;
  lock : Mutex.t;
  mutable last : state; (* all up to this one is known *)
  sure : state Atomic.t; (* whoever sees it sees what is noted of it, too *)
  steps : step Queue.t; (* from that to the last one *)
  since : int Atomic.t; (* of the log before this entry it is not known which collections it is about *)
  mutable observers : int;
  mutable base : Snapshot.t option; (* the last state, while there are any *)
  mutable rests : rest list; (* that nobody was told of yet *)
  mutable saved : Oplog.place; (* the disk has it for certain *)
  mutable asked : float; (* when somebody waited for that last *)
  saves : Bell.t; (* after each time *)
}

let make ~bell store catalog log =
  let none = { id = 0; place = Oplog.start } in
  { store; catalog; log; bell; lock = Mutex.create (); last = none; sure = Atomic.make none; steps = Queue.create (); since = Atomic.make 0; observers = 0;
    base = None; rests = []; saved = Oplog.start; asked = 0.; saves = Bell.make () }

let locked t f = Mutex.protect t.lock f
let sure t = Atomic.get t.sure
let nothing_since t (c : Catalog.collection) lsn = lsn >= max (Atomic.get c.logged) (Atomic.get t.since)

(* ---- what has changed between two states ------------------------------------------------------------------ *)

let written at changes = Live.Written (at, List.map (fun (before, after) -> Live.written ?before ?after ()) changes)

(* The catalog in memory is that of [now]. If it was another one, the collection may have had another table, or none. A document can
   lie in another place by now, and in its old one is none or another: that it has gone from there is told first. *)
let difference t ~was ~now (c : Catalog.collection) =
  let its_table state = (state, Snapshot.read state (fun txn -> Catalog.lies t.catalog txn c)) in
  let read () = Snapshot.between ~was:(its_table was) ~now:(its_table now) in
  let is_another before after = not (Option.equal Bson.equal (Bson.get before "_id") (Bson.get after "_id")) in
  let gone = function
    | Some before, Some after when is_another before after -> Some (Some before, None)
    | _, Some _ -> None
    | gone -> Some gone
  in
  let there = function
    | Some before, Some after when is_another before after -> Some (None, Some after)
    | _, None -> None
    | there -> Some there
  in
  let all () =
    if Snapshot.read was (Catalog.fresh t.catalog) then read ()
    else
      match (read (), read ()) with
      | Some once, Some again -> Some (Seq.append (Seq.map (List.filter_map gone) once) (Seq.map (List.filter_map there) again))
      | _ -> None
  in
  let at = Snapshot.id now in
  match all () with
  | changes -> Option.map (Seq.map (written at)) changes
  (* the catalog is damaged: nobody can say where the documents lie *)
  | exception _ -> Some (Seq.return (Live.Again at))

(* With so many commits before them they are slow. All that comes after those they hear in one piece, once they are there. *)
let most_waiting = 1000

let rest_of t c = List.find_opt (fun rest -> rest.within == c && Option.is_none rest.until) t.rests

let the_rest t rest () =
  let state =
    locked t (fun () ->
        match (List.memq rest t.rests, rest.until) with
        | false, _ -> None (* nobody observes any more *)
        | true, until ->
          t.rests <- List.filter (( != ) rest) t.rests;
          if Option.is_some until then until else Option.map Snapshot.share t.base)
  in
  match state with
  | None -> Seq.Nil
  | Some now ->
    Fanout.on_drained (Live.fan rest.within.live) (fun () -> List.iter Snapshot.release [ rest.was; now ]);
    Store.confirm t.store (Snapshot.id now);
    Option.value ~default:Seq.empty (difference t ~was:rest.was ~now rest.within) ()

let for_observers t ~was ~now ((c : Catalog.collection), changes) =
  let fan = Live.fan c.live and at = Snapshot.id now in
  if (not (Live.is_observed c.live)) || Option.is_some (rest_of t c) then None
  else if Fanout.waiting fan >= most_waiting then begin
    let rest = { within = c; was = Snapshot.share was; until = None } in
    t.rests <- rest :: t.rests;
    Some { of_ = c; what = the_rest t rest; states = [] }
  end
  else
    match changes with
    | Some changes -> Some { of_ = c; what = Seq.return (Live.Written (at, List.rev changes)); states = [] }
    | None -> Option.map (fun what -> { of_ = c; what; states = [ Snapshot.share was; Snapshot.share now ] }) (difference t ~was ~now c)

(* ---- one after the other ------------------------------------------------------------------------------------ *)

(* These two with the lock. [now] is the state that it leads to, if somebody observes. *)
let push t state ?now ~about touched =
  let news = match (t.base, now) with Some was, Some now -> List.filter_map (for_observers t ~was ~now) touched | _ -> [] in
  Queue.add { state; about; news } t.steps;
  t.last <- state;
  Option.iter Snapshot.release t.base;
  t.base <- now

let look_at t now txn =
  let place, about =
    if Oplog.kept t.log then (Oplog.last t.log txn, Oplog.collections t.log txn ~after:t.last.place.lsn) else (t.last.place, None)
  in
  let about = match about with Some names -> List.map (Catalog.collection t.catalog) names | None -> Atomic.set t.since place.lsn; Catalog.named t.catalog in
  let state = { id = Snapshot.id now; place } in
  fun () -> push t state ?now:(if t.observers > 0 then Some (Snapshot.share now) else None) ~about (List.map (fun c -> (c, None)) about)

let add t state touched =
  locked t (fun () ->
      if state.id <= t.last.id then true
      else if state.id > t.last.id + 1 then false
      else
        match if t.observers > 0 then Some (Snapshot.take ~wait:false t.store) else None with
        | exception _ -> false (* it is committed all the same *)
        | Some later when Snapshot.id later > state.id -> Snapshot.release later; false
        | now -> push t state ?now ~about:(List.map fst touched) touched; true)

let tell fans { of_; what; states } =
  let fan = Live.fan of_.live in
  Fanout.enqueue_all fan what;
  if states <> [] then Fanout.on_drained fan (fun () -> List.iter Snapshot.release states);
  if List.memq fan fans then fans else fan :: fans

let confirm t id =
  Store.confirm t.store id;
  let rec go about fans =
    match Queue.peek_opt t.steps with
    | Some step when step.state.id <= id ->
      ignore (Queue.pop t.steps);
      List.iter (fun (c : Catalog.collection) -> Atomic.set c.logged step.state.place.lsn) step.about;
      Atomic.set t.sure step.state;
      go (step.about @ about) (List.fold_left tell fans step.news)
    | _ -> (about, fans)
  in
  let about, fans = locked t (fun () -> go [] []) in
  (* also if it is about nothing: who reads several logs in the order of their times has waited for it *)
  if about = [] then Bell.ring t.bell else List.iter (fun (c : Catalog.collection) -> Bell.ring c.bell) about;
  fans

let needs_base t = t.observers > 0 && Option.is_none t.base

let rec catch_up t ~newest =
  if Store.newest t.store <= t.last.id && not (needs_base t) then []
  else begin
    let now = newest () in
    let news =
      Fun.protect ~finally:(fun () -> Snapshot.release now) (fun () ->
          locked t (fun () ->
              if Snapshot.id now > t.last.id then Snapshot.read now (look_at t now) ()
              else if Snapshot.id now = t.last.id && needs_base t then t.base <- Some (Snapshot.share now));
          confirm t (Snapshot.id now))
    in
    if needs_base t then news @ catch_up t ~newest else news
  end

(* ---- the disk --------------------------------------------------------------------------------------------------- *)

let on_disk t = let { id; place } = sure t in if Store.is_saved t.store id then place else t.saved

let sync t =
  let { place; _ } = sure t in
  t.asked <- Unix.gettimeofday ();
  Store.sync t.store;
  if place.lsn > t.saved.lsn then t.saved <- place;
  Bell.ring t.saves

(* Each time the disk takes all pages that were changed since, and some of them are always the same. So it gets a moment of rest, in
   which often somebody else asks for it. *)
let rest = 0.02

let wait_for_disk t (place : Oplog.place) =
  let has_it () = if (on_disk t).lsn >= place.lsn then Some () else None in
  if Bell.wait t.saves ~seconds:(t.asked +. rest -. Unix.gettimeofday ()) has_it = None then sync t

(* ---- observing ------------------------------------------------------------------------------------------------ *)

let observe t ~newest = locked t (fun () -> t.observers <- t.observers + 1); catch_up t ~newest

(* Those who begin now have seen what is there, or do not ask for it. So what comes then is another piece: of the one that others are still to hear they
   would be told twice, or not at all. *)
let divide t c = match (rest_of t c, t.base) with Some rest, Some now -> rest.until <- Some (Snapshot.share now) | _ -> ()

let from_now t c = locked t (fun () -> divide t c)

let read t c f =
  let state = locked t (fun () -> divide t c; Snapshot.share (Option.get t.base)) in
  Fun.protect (fun () -> Snapshot.read state f) ~finally:(fun () -> Snapshot.release state)

let leave t (c : Catalog.collection) =
  locked t (fun () ->
      t.observers <- t.observers - 1;
      if not (Live.is_observed c.live) then begin
        let its, others = List.partition (fun rest -> rest.within == c) t.rests in
        t.rests <- others;
        List.iter (fun rest -> List.iter Snapshot.release (rest.was :: Option.to_list rest.until)) its
      end;
      if t.observers = 0 then begin
        Option.iter Snapshot.release t.base;
        t.base <- None
      end)
