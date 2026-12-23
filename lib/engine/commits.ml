type state = { id : int; place : Oplog.place }
type news = Live.news Fanout.t list

(* The states are let go of when the observers have heard it. *)
type for_observers = { of_ : Catalog.collection; what : Live.news Seq.t; states : Snapshot.t list }
type step = { state : state; about : Catalog.collection list; news : for_observers list }

type t = {
  store : Store.t;
  catalog : Catalog.t;
  log : Oplog.t;
  bell : Bell.t;
  lock : Mutex.t;
  mutable last : state; (* all up to this one is known *)
  sure : state Atomic.t; (* whoever sees it sees what is noted of it, too *)
  steps : step Queue.t; (* from that to the last one *)
  mutable since : int; (* of the log before this entry it is not known which collections it is about *)
  mutable observers : int;
  mutable base : Snapshot.t option; (* the last state, while there are any *)
  mutable slow : (Catalog.collection * Snapshot.t) list; (* where observers hold up others, and the state that they will have heard of *)
  mutable saved : Oplog.place; (* the disk has it for certain *)
  mutable asked : float; (* when somebody waited for that last *)
  saves : Bell.t; (* after each time *)
}

let make ~bell store catalog log =
  let none = { id = 0; place = Oplog.start } in
  { store; catalog; log; bell; lock = Mutex.create (); last = none; sure = Atomic.make none; steps = Queue.create (); since = 0; observers = 0; base = None; slow = [];
    saved = Oplog.start; asked = 0.; saves = Bell.make () }

let locked t f = Mutex.protect t.lock f
let sure t = Atomic.get t.sure
let nothing_since t (c : Catalog.collection) lsn = lsn >= max c.logged t.since

(* ---- what has changed between two states ------------------------------------------------------------------ *)

let written at changes = Live.Written (at, List.map (fun (before, after) -> Live.written ?before ?after ()) changes)

(* Changes that cannot be read, as in a damaged file, are not passed over in silence: the observers have to look for themselves. *)
let rec or_again at changes () =
  match changes () with
  | Seq.Cons (some, rest) -> Seq.Cons (some, or_again at rest)
  | Seq.Nil -> Seq.Nil
  | exception ((Stack_overflow | Out_of_memory) as e) -> raise e
  | exception _ -> Seq.return (Live.Again at) ()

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
  let what_is_there () = Seq.map (List.filter_map there) (Option.value ~default:Seq.empty (read ())) () in
  let all_of changes =
    if Snapshot.read was (Catalog.fresh t.catalog) then changes else Seq.append (Seq.map (List.filter_map gone) changes) what_is_there
  in
  let at = Snapshot.id now in
  match Option.map all_of (read ()) with
  | changes -> Option.map (fun changes -> or_again at (Seq.map (written at) changes)) changes
  | exception _ -> Some (Seq.return (Live.Again at))

(* With so many commits before them they are slow. All that comes after those they hear in one piece, once they are there. *)
let most_waiting = 1000

let the_rest t (c : Catalog.collection) () =
  let states =
    locked t (fun () ->
        match (List.assq_opt c t.slow, t.base) with
        | Some was, Some now -> t.slow <- List.remove_assq c t.slow; Some (was, Snapshot.share now)
        | _ -> None)
  in
  match states with
  | None -> Seq.Nil
  | Some (was, now) ->
    Fanout.on_drained (Live.fan c.live) (fun () -> List.iter Snapshot.release [ was; now ]);
    Store.confirm t.store (Snapshot.id now);
    Option.value ~default:Seq.empty (difference t ~was ~now c) ()

(* What is written to a time series are buckets, and nobody has asked for these: it was something else when he began. *)
let is_heard (c : Catalog.collection) = Live.is_observed c.live && match c.kind with Series _ -> false | Ordinary | View _ | Capped _ | Clustered _ -> true

let for_observers t ~was ~now ((c : Catalog.collection), changes) =
  let fan = Live.fan c.live and at = Snapshot.id now in
  if (not (is_heard c)) || List.mem_assq c t.slow then None
  else if Fanout.waiting fan >= most_waiting then begin
    t.slow <- (c, Snapshot.share was) :: t.slow;
    Some { of_ = c; what = the_rest t c; states = [] }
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
  let about = match about with Some names -> List.map (Catalog.collection t.catalog) names | None -> t.since <- place.lsn; Catalog.named t.catalog in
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
      List.iter (fun (c : Catalog.collection) -> c.logged <- step.state.place.lsn) step.about;
      Atomic.set t.sure step.state;
      go (step.about @ about) (List.fold_left tell fans step.news)
    | _ -> (about, fans)
  in
  let about, fans = locked t (fun () -> go [] []) in
  (* also if it is about nothing: who reads several logs in the order of their times has waited for it *)
  if about = [] then Bell.ring t.bell else List.iter (fun (c : Catalog.collection) -> Bell.ring c.bell) about;
  fans

let needs_base t = t.observers > 0 && Option.is_none t.base

let rec catch_up ?wait t ~refresh =
  if Store.newest t.store <= t.last.id && not (needs_base t) then []
  else begin
    let now = Snapshot.take ?wait t.store in
    let news =
      Fun.protect ~finally:(fun () -> Snapshot.release now) (fun () ->
          if Snapshot.read now (Catalog.fresh t.catalog) then begin
            locked t (fun () ->
                if Snapshot.id now > t.last.id then Snapshot.read now (look_at t now) ()
                else if Snapshot.id now = t.last.id && needs_base t then t.base <- Some (Snapshot.share now));
            Some (confirm t (Snapshot.id now))
          end
          else None)
    in
    match news with
    | Some news -> if needs_base t then news @ catch_up ?wait t ~refresh else news
    | None -> refresh (); catch_up ?wait t ~refresh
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

let observe t ~refresh = locked t (fun () -> t.observers <- t.observers + 1); catch_up t ~refresh

let read t f =
  let state = locked t (fun () -> Snapshot.share (Option.get t.base)) in
  Fun.protect (fun () -> Snapshot.read state f) ~finally:(fun () -> Snapshot.release state)

let leave t (c : Catalog.collection) =
  locked t (fun () ->
      t.observers <- t.observers - 1;
      if not (Live.is_observed c.live) then begin
        Option.iter Snapshot.release (List.assq_opt c t.slow);
        t.slow <- List.remove_assq c t.slow
      end;
      if t.observers = 0 then begin
        Option.iter Snapshot.release t.base;
        t.base <- None
      end)
