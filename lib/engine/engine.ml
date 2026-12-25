exception Other_format = Catalog.Other_format

type collection = Catalog.collection
type updated = Write.updated = { matched : int; modified : int; upserted : Bson.t option }

(* A write that waits. One that changes the catalog, or makes a collection, is given a transaction [alone]: a table cannot be
   opened in a child. *)
type job = Job : { alone : bool; body : Write.work -> 'a; reply : ('a * Clock.time, exn) result -> unit } -> job

exception Held = Claims.Held

type t = {
  name : string;
  store : Store.t;
  catalog : Catalog.t;
  log : Oplog.t;
  write : Write.t;
  most : int option;
  sw : Eio.Switch.t;
  domain : Domain.id; (* where [sw] is *)
  lock : Eio.Mutex.t; (* whoever has a write transaction *)
  waiting : int Atomic.t; (* for the lock *)
  queue : job option Eio.Stream.t;
  closed : bool Atomic.t;
  ended : unit Eio.Promise.t;
  mutable at_the_end : Eio.Switch.hook; (* what its switch does when it is over *)
  mutable crowded : bool; (* the last batch from the queue had several jobs *)
  mutable at_once : int; (* writes since another fiber could last go on *)
  seen : int Atomic.t; (* the last transaction whose catalog is known to be this one *)
  mutable elsewhere : int; (* and the last that another process has written *)
  turn : int Atomic.t; (* odd while the catalog in memory changes, see [within] *)
  keeper : [ `Nobody | `Writer | `Reader ] Atomic.t; (* who may change that, and open tables, see [known_since] *)
  commits : Commits.t;
  others : Others.t;
  bell : Bell.t; (* when anything was written *)
  mutable held : held option;
  builds : (collection * string list) list Atomic.t; (* the indexes that are being built here, by their names *)
  mutable passes : int; (* how often it was looked for what has expired *)
  mutable expired : int;
  claims : Claims.t; (* what the open drafts have changed *)
  drafts : Draft.t list Atomic.t;
  latest : Snapshot.t option Atomic.t; (* the state that the last of them began with *)
  states : int Atomic.t; (* how many of those there are *)
  draft : (Draft.t * t) option; (* this is one of them, of that engine *)
}

(* A transaction to write in, whose end is [awaited] when the database is closed, or not. *)
and writing = { work : Write.work; within : t; awaited : bool }

(* one that somebody has begun, and in which thread *)
and held = { it : writing; since : float; by : int }

(* ---- transactions ---------------------------------------------------------------------------------- *)

(* who begins to read meanwhile finds out, and begins anew *)
let changing t f =
  Atomic.incr t.turn;
  Fun.protect f ~finally:(fun () -> Atomic.incr t.turn)

let is_still t turn = turn land 1 = 0 && Atomic.get t.turn = turn

(* Another process has changed the catalog. It is read by the transaction that meets this first, and not by one of its own: when that is over, it may have
   changed again. *)
let read_anew t txn = changing t (fun () -> Catalog.reload t.catalog txn; Oplog.reload t.log txn; Store.share_tables txn)

(* The turn from which on the catalog in memory is the one of this transaction, which has begun after [turn]. -1 if somebody else is just changing it, or has
   done so since: this transaction does not know the tables then that were opened for that. Another one has to look, in a moment. *)
let known_since t turn txn =
  if Store.id txn = Atomic.get t.seen || Catalog.fresh t.catalog txn then turn
  else if not (Atomic.compare_and_set t.keeper `Nobody `Reader) then -1
  else
    Fun.protect ~finally:(fun () -> Atomic.set t.keeper `Nobody) (fun () ->
        if not (is_still t turn) then -1 else try read_anew t txn; turn + 2 with e -> Store.give_up_tables txn; raise e)

let let_go t = if Atomic.get t.keeper = `Writer then Atomic.set t.keeper `Nobody
let unlock t = let_go t; Eio.Mutex.unlock t.lock

(* With the lock, and until that is given back nobody else changes what is in memory. A reader still may as long as another process is waited for. *)
let rec begin_ t =
  let_go t;
  let txn = Store.begin_write t.store in
  match
    (* that is a reader, and soon done *)
    while not (Atomic.compare_and_set t.keeper `Nobody `Writer) do Waiting.a_moment () done;
    let next = Atomic.get t.seen + 1 in
    if Store.id txn > next then t.elsewhere <- Store.id txn - 1;
    if Store.knows_tables txn then begin
      if not (Store.id txn = next || Catalog.fresh t.catalog txn) then read_anew t txn;
      Some (Catalog.work t.catalog ~log:(Oplog.added t.log txn) txn)
    end
    else None
  with
  | Some work -> work
  | None -> Store.abort txn; begin_ t
  | exception e -> Store.abort txn; raise e

(* The catalog that readers have of the state of this transaction, which has begun after [turn]. None if it cannot be told in this moment. *)
let as_it_is t turn txn =
  let turn = known_since t turn txn in
  let catalog = Catalog.still t.catalog in
  if is_still t turn then Some catalog else None

(* the newest state, and its catalog *)
let rec begin_reading t begin_ ~read ~end_ =
  let turn = Atomic.get t.turn in
  let it = begin_ () in
  match read it (as_it_is t turn) with
  | Some catalog -> (it, catalog)
  | exception e -> end_ it; raise e
  | None -> end_ it; Waiting.a_moment (); begin_reading t begin_ ~read ~end_

let begin_state t take = fst (begin_reading t take ~read:Snapshot.read ~end_:Snapshot.release)
let newest ?wait t () = begin_state t (fun () -> Snapshot.take ?wait t.store)

let give_up (w : Write.work) =
  List.iter (fun undo -> undo ()) w.undo;
  Store.abort w.txn

let follow t follows (w : Write.work) =
  w.undo <- Oplog.follow t.log w.txn follows :: w.undo;
  Catalog.announce t.catalog w

(* [known]: nobody else has written anything before it that is not known here *)
type committed = { id : int; time : Clock.time; known : bool }

(* What it has written until now is one transaction in the log. *)
let seal t ?by ?share ?time (w : Write.work) =
  if Oplog.follows t.log && Oplog.count w.log > 0 then follow t false w;
  w.log <- Oplog.seal t.log w.txn ?session:by ?share ?time w.log

(* the last that is written, and where the log ends then *)
let close t ?by (w : Write.work) =
  Store.check_whole w.txn;
  Store.check_alone w.txn;
  Catalog.pack w;
  Catalog.write_texts w;
  Catalog.pack_columns w;
  seal t ?by w;
  let place = Oplog.close t.log w.txn w.log in
  Catalog.settle w;
  place

(* with the lock still held, as soon as others see it *)
let seen t (w : Write.work) (place : Oplog.place) id =
  if w.after <> [] then changing t (fun () -> List.iter (fun after -> after ()) (List.rev w.after); Catalog.show t.catalog w.altered);
  if id = 0 then { id; time = place.time; known = true }
  else begin
    Atomic.set t.seen id;
    Oplog.committed t.log ~id place;
    { id; time = place.time; known = Commits.add t.commits { id; place } w.touched }
  end

let commit t ?by (w : Write.work) =
  match let place = close t ?by w in (place, Store.commit w.txn) with
  | place, id -> seen t w place id
  | exception e -> give_up w; raise e

let lock t =
  Atomic.incr t.waiting;
  Fun.protect (fun () -> Eio.Mutex.lock t.lock) ~finally:(fun () -> Atomic.decr t.waiting)

(* What goes wrong there does not end the switch, which is the application's: who needs the same finds that out as well. *)
let in_background ~sw f = Turns.alone (fun () -> Eio.Fiber.fork_daemon ~sw (fun () -> Hearer.contained f (); `Stop_daemon))

let beside t f = if Domain.self () = t.domain && Waiting.in_fiber () then in_background ~sw:t.sw f else Turns.alone (Hearer.contained f)

(* in nobody's name, and also when whoever has begun it is to end *)
let undisturbed f = Turns.alone (fun () -> match Eio.Cancel.protect f with v -> v | exception Effect.Unhandled _ -> f ())

(* In a fiber of their own, for an observer may write, and this one may have to do it. *)
let tell t news = if news <> [] then beside t (fun () -> List.iter Fanout.pump news)

(* What is left to be done when the lock is free: to wait for the disk, and to tell of it. The transaction is there by now, so that it
   cannot be looked at what it has changed, for want of memory or of a place among the readers, is not told to whoever wrote it. *)
let after t { id; known; _ } =
  if id > 0 then begin
    let look ?wait () = tell t (Commits.catch_up t.commits ~newest:(newest ?wait t)) in
    if not known then (try look ~wait:false () with _ -> beside t look);
    tell t (Commits.confirm t.commits id);
    Store.ring t.store
  end

(* What [body] writes is there with the rest of the transaction or, if it raises, nothing of it is. *)
let inside (w : Write.work) body =
  Store.check_whole w.txn;
  Catalog.settle w;
  let txn = Store.child w.txn in
  let child =
    { (Catalog.work w.catalog ~log:w.log txn) with
      created = w.created; gone = w.gone; kinds = w.kinds; built = w.built; altered = w.altered; touched = w.touched; kept = w.kept;
      texts = Text_writer.within w.texts txn; columns = w.columns; notes = w.notes;
      pace = w.pace; effort = w.effort; hint = w.hint; misfit = w.misfit; unchecked = w.unchecked; verbatim = w.verbatim; guard = w.guard }
  in
  match let v = body child in Store.check_whole txn; Catalog.settle child; v with
  | exception e -> w.clash <- child.clash; w.invalid <- child.invalid; give_up child; raise e
  | v ->
    (match Store.commit_child child.txn ~into:w.txn with
     | () -> ()
     | exception e -> give_up child; raise e);
    w.created <- child.created;
    w.gone <- child.gone;
    w.kinds <- child.kinds;
    w.built <- child.built;
    w.altered <- child.altered;
    w.log <- child.log;
    w.touched <- child.touched;
    w.kept <- child.kept;
    w.texts <- Text_writer.within child.texts w.txn;
    w.columns <- child.columns;
    w.notes <- child.notes;
    w.undo <- child.undo @ w.undo;
    w.after <- child.after @ w.after;
    v

let apart w (Job { body; reply; _ }) = match inside w body with v -> fun time -> reply (Ok (v, time)) | exception e -> fun _ -> reply (Error e)

exception Spoilt

(* That has its price, and what is refused is nearly always refused before anything is written: nothing of it is there then. *)
let beside (w : Write.work) (Job { body; reply; _ }) =
  let before = Store.writes w.txn in
  match let v = body w in Catalog.pack w; v with
  | v -> fun time -> reply (Ok (v, time))
  | exception e when Store.writes w.txn = before -> w.late <- []; fun _ -> reply (Error e)
  | exception _ -> raise Spoilt

(* If the disk is full, that may be for one of the jobs, and they are done again one by one. *)
let rec run_together t ~how jobs =
  let w = begin_ t in
  match List.map (how w) jobs with
  | exception Spoilt -> give_up w; run_together t ~how:apart jobs
  | exception e -> give_up w; raise e
  | replies -> (
    match commit t w with
    | committed -> (Some committed, (fun () -> List.iter (fun reply -> reply committed.time) replies), [])
    | exception _ -> (None, ignore, jobs))

let run_alone t (Job { body; reply; _ }) =
  let w = begin_ t in
  match body w with
  | exception e -> give_up w; (None, (fun () -> reply (Error e)), [])
  | v -> let committed = commit t w in (Some committed, (fun () -> reply (Ok (v, committed.time))), [])

(* that nothing of a write was done, since the fiber has ended that takes them from the queue *)
exception Not_begun

let refuse e (Job { reply; _ }) = reply (Error e)

(* With the lock held, which it gives back before it waits for the disk. Those that it says are to be done again, each by itself. *)
let run t jobs =
  match
    let ((committed, _, _) as result) =
      Fun.protect ~finally:(fun () -> unlock t) (fun () -> match jobs with [ job ] -> run_alone t job | _ -> run_together t ~how:beside jobs)
    in
    Option.iter (after t) committed;
    result
  with
  | exception e -> List.iter (refuse e) jobs; []
  | _, answer, again -> answer (); again

let most_together = 1000

(* What is in the queue once the lock is there is one batch: the longer the disk took for the last one, the more it is. When the switch is over, what was
   begun is done to its end. *)
let rec write_all t =
  let rec take jobs n =
    match if n = most_together then None else Eio.Stream.take_nonblocking t.queue with
    | None -> (List.rev jobs, None, false)
    | Some None -> (List.rev jobs, None, true)
    | Some (Some (Job { alone = true; _ } as job)) -> (List.rev jobs, Some job, false)
    | Some (Some job) -> take (job :: jobs) (n + 1)
  in
  let to_the_end jobs = Eio.Cancel.protect (fun () -> run t jobs) in
  let by_itself job = match lock t with () -> ignore (to_the_end [ job ]) | exception _ -> refuse Not_begun job in
  match Eio.Stream.take t.queue with
  | None -> ()
  | Some (Job { alone; _ } as job) ->
    (try lock t with e -> refuse Not_begun job; raise e);
    let jobs, next, last = if alone then ([ job ], None, false) else take [ job ] 1 in
    t.crowded <- List.compare_length_with jobs 1 > 0 || next <> None;
    List.iter by_itself (to_the_end jobs);
    Option.iter by_itself next;
    (* those who have waited for the disk together may have more to write, and wait together again *)
    if t.crowded then Eio.Fiber.yield ();
    if not last then write_all t

exception Closed = Store.Closed
let is_closed t = Atomic.get t.closed || Store.is_of_parent t.store

(* what comes when nobody takes it any more *)
let rec refuse_rest t =
  match Eio.Stream.take_nonblocking t.queue with
  | Some job -> Option.iter (refuse Not_begun) job; refuse_rest t
  | None -> ()

let written : Clock.time ref Eio.Fiber.key = Eio.Fiber.create_key ()
let at time = if time > Clock.none && Waiting.in_fiber () then Option.iter (fun last -> last := time) (Eio.Fiber.get written)

(* Whoever finds nobody else writing does it at once, which saves the way through the queue. Where many write they all go
   through it, and so do those who come while somebody waits for the disk: they will wait for it together. Nobody takes them
   from there any more when the switch has failed. Then whoever has to write something at its end does it without the queue. *)
let rec to_the_file t ~alone body =
  if is_closed t then raise Closed;
  let is_here = Domain.self () = t.domain && Waiting.in_fiber () and has_ended () = Eio.Promise.is_resolved t.ended in
  let is_free () = (not t.crowded) && Eio.Stream.length t.queue = 0 && not (Store.saving t.store) in
  let has_lock () = if has_ended () then begin lock t; true end else is_free () && Eio.Mutex.try_lock t.lock in
  let result =
    if is_here && has_lock () then begin
      let result = ref (Error Closed) in
      Eio.Cancel.protect (fun () ->
          ignore (run t [ Job { alone; body; reply = (fun r -> result := r) } ]);
          (* without a disk to wait for, a loop of writes would keep all others waiting *)
          t.at_once <- (t.at_once + 1) mod 32;
          if t.at_once = 0 then Eio.Fiber.yield ());
      !result
    end
    else begin
      let promise, resolver = Eio.Promise.create () in
      Eio.Stream.add t.queue (Some (Job { alone; body = Turns.lent body; reply = Eio.Promise.resolve resolver }));
      if Atomic.get t.closed || has_ended () then begin Waiting.await t.ended; refuse_rest t end;
      Waiting.await promise
    end
  in
  match result with
  | Ok (v, time) -> at time; v
  | Error Not_begun -> if is_here then to_the_file t ~alone body else raise Closed
  | Error e -> raise e

let submit t ~alone body = match t.draft with Some (draft, _) -> Draft.write draft body | None -> to_the_file t ~alone body

type session = Writing of writing | Reading of { at : [ `R ] Store.txn; catalog : Catalog.t }

let session within work = Writing { work; within; awaited = true }
let this_thread () = Thread.id (Thread.self ())
let is_over () = invalid_arg "Engine: this transaction is over"

let going_on it =
  let is_closed = Atomic.get it.within.closed in
  if is_closed && (Store.is_over it.work.txn || not (it.awaited || Store.is_used it.work.txn)) then raise Closed;
  if Store.is_over it.work.txn then is_over ()

let to_write = function
  | Writing it -> going_on it; it
  | Reading _ -> Query.Refused.refuse 20 "nothing can be written into a snapshot"

let using it f = Store.using it.work.txn (fun () -> f it.work)

let written_in tx f = using (to_write tx) f
let aside tx f = match tx with Writing it -> Store.aside it.work.txn f | Reading _ -> f ()

(* Of what ends in the middle a part is written, and a program may go on all the same. *)
let whole_in tx f =
  let it = to_write tx in
  Store.check_whole it.work.txn;
  let before = Store.writes it.work.txn in
  try Store.change it.work.txn (fun () -> f it.work) with e -> if Store.writes it.work.txn > before then Store.spoil it.work.txn e; raise e

let accompanied w ?pace ?effort ?hint f = if pace = None && effort = None && hint = None then f w else Catalog.accompanied w ?pace ?effort ?hint f

let index_of ?min ?max ?collation (c : collection) hint =
  if hint = None && not (min = None && max = None) then
    Query.Refused.refuse 291 "When using min()/max() a hint of which index to use must be provided";
  Option.map (fun index -> { Catalog.on = c.name; index; min; max; collation }) hint

(* The function gets the collection as it is in that transaction. *)
let writing t ?tx ?pace ?effort ?hint (c : collection) body =
  let body (w : Write.work) = let c = Catalog.seen w.catalog c in Views.refuse w c; accompanied w ?pace ?effort ?hint (fun w -> body w c) in
  match tx with Some tx -> whole_in tx body | None -> submit t ~alone:((Catalog.at_rest c).records = None) body

(* what changes the catalog has a transaction to itself, or is part of an open one *)
let change t ?tx body = match tx with Some tx -> whole_in tx body | None -> submit t ~alone:true body

(* What an open draft has changed stops those who write for themselves, if they heed it. *)
let heeding t (w : Write.work) f =
  if Claims.is_empty t.claims then f w
  else begin
    let before = w.guard and check what = Option.iter (fun holder -> raise (Held holder)) (Claims.holder t.claims what) in
    w.guard <- Some { document = (fun c key -> check (Claims.document c key)); value = (fun c index key -> check (Claims.value c index key)) };
    Fun.protect (fun () -> f w) ~finally:(fun () -> w.guard <- before)
  end

let together t ?(alone = false) ?(heeds = false) f =
  let f (w : Write.work) = f (session t w) in
  if Option.is_some t.draft then submit t ~alone (fun w -> Store.in_turn w.txn (fun () -> f w))
  else submit t ~alone (if heeds then fun w -> heeding t w f else f)
let is_heeding tx = Option.is_some (to_write tx).work.guard
let part tx f = let { work; within; _ } = to_write tx in Store.change work.txn (fun () -> inside work (fun w -> f (session within w)))
let clash tx = (to_write tx).work.clash
let invalid tx = (to_write tx).work.invalid

let on_misfit tx tell f =
  written_in tx @@ fun w ->
  let before = w.misfit in
  w.misfit <- Some tell;
  Fun.protect (fun () -> f tx) ~finally:(fun () -> w.misfit <- before)

let unchecked tx f =
  written_in tx @@ fun w ->
  let before = w.unchecked in
  w.unchecked <- true;
  Fun.protect (fun () -> f tx) ~finally:(fun () -> w.unchecked <- before)

let verbatim tx f =
  written_in tx @@ fun w ->
  let before = w.verbatim in
  w.verbatim <- true;
  Fun.protect (fun () -> f tx) ~finally:(fun () -> w.verbatim <- before)

let begin_writing t ~awaited =
  lock t;
  match if Atomic.get t.closed then raise Closed else begin_ t with
  | work ->
    let it = { work; within = t; awaited } in
    t.held <- Some { it; since = Unix.gettimeofday (); by = this_thread () };
    Writing it
  | exception e -> unlock t; raise e

let store t = if Atomic.get t.closed then raise Closed else t.store

let begin_snapshot t =
  let at, catalog = begin_reading t (fun () -> Store.begin_read (store t)) ~read:( |> ) ~end_:(Store.end_read t.store) in
  Reading { at; catalog }

(* Its catalog is that of the state it began in, and says nothing of where things lie in the files now. *)
let is_no_draft t = if Option.is_some t.draft then invalid_arg "Engine: a draft is a transaction, and has none"

let begin_txn ?(snapshot = false) ?(awaited = false) t =
  is_no_draft t;
  if snapshot then begin_snapshot t else begin_writing t ~awaited

(* a large one waits while it is written, and is not given up any more *)
let end_txn t f =
  t.held <- None;
  Fun.protect f ~finally:(fun () -> unlock t)

let commit_txn t ?by = function
  | Writing it ->
    going_on it;
    let committed = end_txn t (fun () -> Eio.Cancel.protect (fun () -> commit t ?by it.work)) in
    Eio.Cancel.protect (fun () -> after t committed);
    at committed.time
  | Reading { at; _ } -> Store.end_read t.store at

let abort_txn t = function
  | Writing { work; _ } -> if not (Store.is_over work.txn) then end_txn t (fun () -> give_up work)
  | Reading { at; _ } -> Store.end_read t.store at

let moment = function Writing { work; _ } -> Store.id work.txn - 1 | Reading { at; _ } -> Store.id at
let transaction_held_for t = Option.map (fun held -> Unix.gettimeofday () -. held.since) t.held
let others_wait t = Atomic.get t.waiting > 0 || Eio.Stream.length t.queue > 0

(* ---- several databases *)

(* odd while a commit is there in some of them and not yet in others *)
let passing = Process.once (fun () -> (Mutex.create (), Atomic.make 0))

let entries (_, (w : Write.work)) = Oplog.count w.log
let sum of_ works = List.fold_left (fun n it -> n + of_ it) 0 works

(* What a client has done in one transaction has one time, and each log tells its share of it for who reads several as one, where they are in the order of
   their names. Otherwise the times are in the order of these. *)
let seal_all ?by works =
  match List.filter (fun it -> entries it > 0) works with
  | _ :: _ :: _ as written when by <> None ->
    let all = sum entries written in
    let time = Clock.take all ~after:(List.fold_left (fun time (t, _) -> max time (Oplog.latest t.log)) Clock.none written) in
    let one ahead ((t, w) as it) = let after = ahead + entries it in seal t ?by ~share:{ ahead; all } ~time w; after in
    ignore (List.fold_left one 0 (List.sort (fun (a, _) (b, _) -> String.compare a.name b.name) written))
  | written -> List.iter (fun (t, w) -> seal t ?by w) written

(* [read]: the states of those in which nothing was written. [lost]: those that could not be put in place though it is decided. Whoever writes there next does
   that. *)
type outcome = { there : (t * committed) list; read : (t * int) list; lost : (t * exn) list; apart : bool (* on several disks *) }

(* All of these are over then. *)
let commit_all works =
  let has_written ((_, (w : Write.work)) as it) = Store.writes w.txn > 0 || entries it > 0 in
  let written, others = List.partition has_written works in
  let read = List.map (fun (t, (w : Write.work)) -> (t, Store.id w.txn - 1)) others in
  List.iter (fun (_, w) -> give_up w) others;
  match written with
  | [] -> { there = []; read; lost = []; apart = false }
  | [ (t, w) ] -> { there = [ (t, commit t w) ]; read; lost = []; apart = false }
  | _ -> (
    let decided () =
      let places = List.map (fun (t, w) -> close t w) written in
      let apart = Store.decide (List.map (fun (t, (w : Write.work)) -> (t.store, w.txn)) written) in
      (apart, List.combine written places)
    in
    let put_in_place ((t, (w : Write.work)), place) =
      match Store.commit w.txn with id -> Either.Left (t, seen t w place id) | exception e -> give_up w; Right (t, e)
    in
    match decided () with
    | exception e -> List.iter (fun (_, w) -> give_up w) written; raise e
    | apart, all ->
      let one_passes, passing = passing () in
      let put_all () = Fun.protect (fun () -> List.partition_map put_in_place all) ~finally:(fun () -> Atomic.incr passing) in
      let there, lost = Mutex.protect one_passes (fun () -> Atomic.incr passing; put_all ()) in
      { there; read; lost; apart })

let in_order ts = List.sort_uniq (fun a b -> String.compare (Store.dir a.store) (Store.dir b.store)) ts

let locked ts f =
  let rec go = function [] -> f () | t :: rest -> lock t; Fun.protect ~finally:(fun () -> unlock t) (fun () -> go rest) in
  go (in_order ts)

(* Whoever waits for one of the parent of this process would do it for ever. *)
let all_open ts = if List.exists is_closed ts then raise Closed

let its ts works = List.fold_left (fun all t -> if List.mem_assq t all then all else (t, List.assq t works) :: all) [] ts |> List.rev

(* What [f] writes into these is one commit. *)
let at_once ts f =
  let works = ref [] in
  match List.iter (fun t -> works := (t, begin_ t) :: !works) (in_order ts); f !works with
  | exception e -> List.iter (fun (_, w) -> give_up w) !works; raise e
  | v -> (v, Eio.Cancel.protect (fun () -> commit_all (its ts !works)))

(* Of those that were written, one that wants to wait for the disk does it for all, unless they are on several. What was only read can be from somebody who is
   still waiting for the disk, and is not to be lost if what was made of it is not. If the disk fails in one of them, the news of the others are told all the
   same. Gives where it has failed, and the latest time. *)
let told { there; read; lost; apart } =
  let waits, others = List.partition (fun (t, _) -> Store.durability t.store = Full) there in
  let is_there_all_the_same e = Store.Disk_failed (Printexc.to_string e ^ ": this transaction is there, but not in each of its databases yet") in
  let failed = ref (List.map (fun (t, e) -> (t, is_there_all_the_same e)) lost) in
  let or_failed f (t, it) = try f t it with e -> failed := (t, e) :: !failed in
  let for_all others t it = after t it; if not apart then List.iter (fun (t, it) -> Store.is_there t.store it.id) others in
  Eio.Cancel.protect (fun () ->
      (match waits with first :: rest -> or_failed (for_all rest) first; List.iter (or_failed after) rest | [] -> ());
      List.iter (or_failed after) others;
      if there <> [] then List.iter (or_failed (fun t id -> Store.confirm t.store id)) read);
  (!failed, List.fold_left (fun time (_, it) -> max time it.time) Clock.none there)

let in_all ts ?by f =
  List.iter is_no_draft ts;
  all_open ts;
  let body works = let v = f (fun t -> session t (List.assq t works)) in seal_all ?by (its ts works); v in
  let v, outcome = locked ts (fun () -> at_once ts body) in
  match told outcome with (_, e) :: _, _ -> raise e | [], time -> at time; v

(* ---- many at a time *)

(* those that begin in the same state have one reader for it *)
let newest_state t =
  let is_newest state = Snapshot.id state = Store.newest t.store in
  match Option.bind (Atomic.get t.latest) (fun state -> if is_newest state then Snapshot.share_if_used state else None) with
  | Some state -> state
  | None ->
    let take () = let state = Snapshot.take (store t) ~over:(fun () -> Atomic.decr t.states) in Atomic.incr t.states; state in
    let state = begin_state t take in
    Atomic.set t.latest (Some state);
    state

type state = Snapshot.t

let forget = Snapshot.release

(* In a copy what is still to come may have been written long ago. *)
let is_settled t now = Store.settle t.store now && not (Oplog.follows t.log)

(* A transaction that is just being ended may have an earlier time. *)
let whole_until time (t, state) =
  match is_settled t time && Store.newest t.store = Snapshot.id state with
  | true -> time
  | false -> Snapshot.read state (fun txn -> (Oplog.last t.log txn).time)
  | exception _ -> time

(* If each is still the newest after all were taken, nobody has written in between. Another process puts its commit in place in one after the other, but before
   that it says in all of them that it is coming. This is asked first: the other way round, one that came into place between the two questions would be missed.
   It is asked of one alone, too, for what is coming there may have been seen in another one before. One that is just being closed has none. *)
let rec now ts =
  let _, passing = passing () in
  let before = Atomic.get passing and time = Clock.now () in
  let states = List.filter_map (fun t -> match newest_state t with state -> Some (t, state) | exception _ -> None) ts in
  let is_newest (t, state) = match (not (Store.is_coming t.store)) && Store.newest t.store = Snapshot.id state with it -> it | exception _ -> true in
  if before land 1 = 0 && List.for_all is_newest states && Atomic.get passing = before then
    (List.fold_left (fun least it -> min least (whole_until time it)) time states, states)
  else begin List.iter (fun (_, state) -> forget state) states; Waiting.a_moment (); now ts end

let rec change_list list f = let l = Atomic.get list in if not (Atomic.compare_and_set list l (f l)) then change_list list f

let draft ?at t =
  is_no_draft t;
  let state = match at with Some state -> state | None -> ( match now [ t ] with _, [ (_, state) ] -> state | _ -> raise Closed) in
  match Draft.begin_ ~name:t.name t.write t.claims state with
  | exception e -> Snapshot.release state; raise e
  | draft ->
    change_list t.drafts (List.cons draft);
    let own = Draft.own draft in
    { t with catalog = own.catalog; log = own.log; write = own; draft = Some (draft, t) }

let of_draft t = match t.draft with Some it -> it | None -> invalid_arg "Engine: this is no draft"
let states t = Atomic.get t.states
let drafted t = Draft.bytes (fst (of_draft t))
let has_written t = Draft.has_written (fst (of_draft t))
let is_own = Catalog.is_own

(* A draft brings documents with it, and collections that it has made with their indexes. Of whatever else is done to a collection nobody would ever see
   anything. *)
let outside t name = if Option.is_some t.draft then Query.Refused.refuse 263 "Cannot run '%s' in a multi-document transaction." name

let end_draft t =
  let draft, real = of_draft t in
  change_list real.drafts (List.filter (( != ) draft));
  Draft.end_ draft

type holder = Claims.owner

let await_end = Claims.await

let holders t names =
  let uses draft = List.exists (fun name -> List.mem name names) (Draft.names draft) in
  List.map Draft.owner (List.filter uses (Atomic.get t.drafts))

(* What a reader finds in memory has to fit the state that it sees on disk. So the catalog is taken along at the beginning, and whatever becomes of it later,
   however long this takes, is no concern of this reader. *)
let rec within t ~using f =
  if Atomic.get t.closed then raise Closed;
  let turn = Atomic.get t.turn in
  let once txn = match as_it_is t turn txn with Some catalog -> Some (f catalog (txn : [ `R ] Store.txn :> [ `R | `W ] Store.txn)) | None -> None in
  match using once with Some x -> x | None -> Waiting.a_moment (); within t ~using f

(* What the catalog says alone needs no transaction if nobody has written since the last one that is known here, as is nearly always so. *)
let at_hand t look =
  let turn = Atomic.get t.turn and is_own = Option.is_some t.draft in
  let undisturbed () = is_own || is_still t turn in
  match if undisturbed () && (is_own || Store.newest t.store = Atomic.get t.seen) then Some (look ()) else None with
  | found -> if undisturbed () then found else None
  | exception e -> if undisturbed () then raise e else None

let in_state t ?tx ?pace ?effort ?hint (f : [ `R | `W ] Catalog.work -> 'a) : 'a =
  let own catalog txn = f (Catalog.work catalog ?pace ?effort ?hint txn) in
  match tx with
  | Some (Writing it) ->
    going_on it;
    Store.check_whole it.work.txn;
    Store.ask it.work.txn (fun () -> Catalog.settle it.work; accompanied (it.work :> [ `R | `W ] Catalog.work) ?pace ?effort ?hint f)
  | _ when Atomic.get t.closed -> raise Closed
  | None ->
    let read () = match t.draft with Some (draft, _) -> Draft.read draft own | None -> within t ~using:(Store.read t.store) own in
    if pace = None then read () else Elsewhere.able read
  | Some (Reading { at; catalog }) ->
    if Store.is_over at then is_over ();
    Store.go_on t.store at (fun txn -> own catalog (txn :> [ `R | `W ] Store.txn))

(* The function gets the collection as it is in that state, as with [writing]. *)
let reading t ?tx ?pace ?effort ?hint c f = in_state t ?tx ?pace ?effort ?hint (fun w -> f w (Catalog.seen w.catalog c))

(* ---- collections and documents -------------------------------------------------------------------------- *)

(* a draft reads there what is new to it *)
let in_catalog t f = match t.draft with Some (draft, _) -> Draft.using draft f | None -> f ()

let collection t name =
  if name = "" || String.length name > 255 || String.contains name '\000' || String.contains name '$' then Query.Refused.refuse 73 "Invalid collection name: %S" name;
  in_catalog t (fun () -> Catalog.collection t.catalog name)

let collection_opt t ?tx name =
  match tx with
  | Some (Writing { work; _ }) -> Catalog.find work name
  | Some (Reading { catalog; _ }) -> Catalog.existing catalog name
  | None -> in_catalog t (fun () -> Catalog.existing t.catalog name)

let collection_names ?tx t =
  let there =
    match tx with
    | Some (Writing { work; _ }) -> List.filter (Catalog.is_there work) (Catalog.named work.catalog)
    | Some (Reading { catalog; _ }) -> Catalog.all catalog
    | None -> in_catalog t (fun () -> Catalog.all t.catalog)
  in
  List.map (fun (c : collection) -> c.name) there
let name (c : collection) = c.name

(* Another process can have made the collection, and only within a transaction it is sure that this is known here. *)
let vars_in w c vars = Views.vars (Catalog.kind w c) c (Option.value ~default:Query.Vars.none vars)

let insert_in t w ?make_id c doc =
  match Catalog.series w c with None -> Write.insert t.write w c ?make_id doc | Some series -> Packing.insert t.write w c series doc

let insert t ?tx ?effort ?make_id c doc = writing t ?tx ?effort c (fun w c -> insert_in t w c ?make_id doc)

let insert_encoded t ?tx ?effort ?make_id c encoded =
  writing t ?tx ?effort c (fun w c ->
      match if Catalog.series w c = None && Place.has_ids c then Sent.arranged encoded else "" with
      | "" -> ignore (insert_in t w c ?make_id (Codec.decode encoded))
      | encoded -> Write.insert_arranged t.write w c encoded)

let insert_raw t ?tx ?effort c doc =
  writing t ?tx ?effort c (fun w c ->
      match Catalog.series w c with
      | Some series -> Packing.insert_raw t.write w c series doc
      | None -> Query.Refused.refuse 72 "only a time series has buckets, and not %s" c.name)

(* a document is refused before anything of it is written, so the others need no transactions of their own *)
let insert_many t ?tx ?(ordered = true) c docs =
  writing t ?tx c (fun w c ->
      let rec go = function
        | [] -> []
        | doc :: rest -> (
          match insert_in t w c doc with
          | id -> Ok id :: go rest
          | exception ((Query.Refused.Refused _ | Invalid_argument _) as e) -> if ordered then [ Error e ] else Error e :: go rest)
      in
      go docs)

let update t ?tx ?pace ?effort ?hint c ~multi ~upsert ?sort ?filters ?vars ?make_id selector change =
  writing t ?tx ?pace ?effort ?hint:(index_of c hint) c (fun w c ->
      match Catalog.series w c with
      | None -> Write.update t.write w c ~multi ~upsert ?sort ?filters ?vars ?make_id selector change
      | Some series -> Packing.update t.write w c series ~multi ~upsert ?filters ~vars:(vars_in w c vars) selector change)

let remove t ?tx ?pace ?effort ?hint ?(multi = true) ?vars c selector =
  writing t ?tx ?pace ?effort ?hint:(index_of c hint) c (fun w c ->
      match Catalog.series w c with
      | None -> Write.remove t.write w c ~multi ?vars selector
      | Some series -> Packing.remove t.write w c series ~multi (Query.Matcher.compile ~vars:(vars_in w c vars) selector))

let known t ?tx (c : collection) f =
  match if tx = None then at_hand t (fun () -> let c = Catalog.at_rest c in f c.kind c) else None with
  | Some found -> found
  | None -> reading t ?tx c (fun w c -> f (Catalog.kind w c) c)

let vars t ?tx c vars = known t ?tx c (fun kind c -> Views.vars kind c vars)
let vars_of t ?tx c given = vars t ?tx c (Option.value ~default:Query.Vars.none given)

(* Several measurements can have the same _id. *)
let is_unique kind = not (Kind.is_series kind)

let query ~unique ~vars ?sort ?skip ?limit ?fields selector = Observer.query ~vars ~unique (Backend.query ~selector ?sort ?skip ?limit ?fields ())

let find_and_modify t ?tx ?pace ?effort ?hint ?sort ?fields ?(upsert = false) ?filters ?vars ?make_id c selector what =
  writing t ?tx ?pace ?effort ?hint:(index_of c hint) c (fun w c ->
      let vars = { (vars_in w c vars) with meta = Query.Scored.lost } in
      let q = query ~unique:(fun () -> is_unique (Catalog.kind w c)) ~vars ?sort ?fields selector in
      match Catalog.series w c with
      | None -> Write.find_and_modify t.write w c q ~upsert ?filters ~vars ?make_id what
      | Some series -> Packing.find_and_modify t.write w c series q what)

(* ---- reading ---------------------------------------------------------------------------------------------- *)

let natural = function Bson.Document [ ("$natural", _) ] as sort -> Some sort | _ -> None
let stages_of = Query.Aggregate.of_find

let below t ?tx c =
  let c, stages = reading t ?tx c Views.below in
  ((match tx with Some (Reading _) -> c | Some (Writing _) | None -> collection t c.name), stages)

(* a pipeline over a view is one over the collection below it, with the stages of the view before its own *)
let unfolded w ~vars (view : Catalog.collection) stages =
  let c, below = Views.below w view in
  (c, Query.Aggregate.compile ~vars ~indexes:(Reader.indexes w c) ~from:view.name ~view:below stages)

let from_view t w ~vars ?sort ?into ?written c stages =
  let c, pipeline = unfolded w ~vars c stages in
  (* an index that was named is one of the collection below *)
  w.hint <- Option.map (fun hint -> { hint with Catalog.on = c.name }) w.hint;
  Reader.aggregate ?most:t.most ~vars ?sort ?into ?written w c pipeline

let find t ?tx ?pace ?effort ?hint ?vars ?sort ?skip ?limit ?fields c selector =
  reading t ?tx ?pace ?effort ?hint:(index_of c hint) c (fun w c ->
      let vars = vars_in w c vars in
      if Views.is_one w c then from_view t w ~vars ?sort:(Option.bind sort natural) c (stages_of ?sort ?skip ?limit ?fields selector)
      else Reader.all ?most:t.most w c (query ~unique:(fun () -> is_unique (Catalog.kind w c)) ~vars ?sort ?skip ?limit ?fields selector))

let find_one t ?tx ?vars ?sort ?skip ?fields c selector =
  match find t ?tx ?vars ?sort ?skip ?fields ~limit:1 c selector with [] -> None | d :: _ -> Some d

let get t ?tx c id =
  reading t ?tx c (fun w c ->
      match Catalog.series w c with
      | None -> Reader.get w c id ~give:Raw.document
      | Some series ->
        let q = query ~unique:(fun () -> is_unique (Catalog.kind w c)) ~vars:(vars_in w c None) ~limit:1 (Bson.doc [ ("_id", Bson.doc [ ("$eq", id) ]) ]) in
        List.nth_opt (fst (Reader.next_measured w c series q ~from:None ~docs:1 ~bytes:max_int)) 0)

let count t ?tx ?pace ?effort ?hint ?most ?vars c selector =
  let counted docs = Option.value ~default:0 (Option.bind (List.nth_opt docs 0) (fun doc -> Bson.get_int doc "n")) in
  reading t ?tx ?pace ?effort ?hint:(index_of c hint) c (fun w c ->
      let vars = vars_in w c vars in
      if Views.is_one w c then counted (from_view t w ~vars c (stages_of ?limit:most selector @ [ Bson.doc [ ("$count", Bson.str "n") ] ]))
      else Reader.count w c ?most (Query.Matcher.compile ~vars selector))

let distinct t ?tx ?pace ?effort ?hint ?vars c key selector =
  reading t ?tx ?pace ?effort ?hint:(index_of c hint) c (fun w c ->
      let vars = vars_in w c vars in
      if Views.is_one w c then Query.Distinct.(values ?collation:vars.collation (path key)) (List.to_seq (from_view t w ~vars c (stages_of selector)))
      else Reader.distinct w c ?collation:vars.collation (Query.Matcher.compile ~vars selector) key)

let indexes ?tx ?(unfinished = false) (c : collection) =
  let shown (i : Catalog.index) = if (i.ready || unfinished) && i.spec.name <> Query.Key.id.name then Some i.shown else None in
  match tx with
  | Some (Writing { work; _ }) -> Reader.indexes work c
  | Some (Reading { catalog; _ }) -> List.filter_map shown (Catalog.seen catalog c).indexes
  | None -> List.filter_map shown (Catalog.at_rest c).indexes

(* What a pipeline reads has to stay as it was before. So what comes out is written at once, unless that is merged into what is read, or this
   transaction has written some of that: then all of it is read first. What is made anew has a place of its own until the end. *)
let write_out t ?tx ?pace ?effort ?hint (o : Query.Output.t) ~reads (run : ?into:Query.Output.writing -> Write.work -> Bson.t list) =
  if Option.fold ~none:false ~some:(( <> ) t.name) o.db then Query.Refused.refuse 40601 "a pipeline of %s can only write into this database here" t.name;
  let c = collection t o.into in
  let is_merged = match o.how with Merged _ -> true | Anew _ -> false in
  if Option.is_some t.draft && not is_merged then Query.Refused.refuse 263 "$out cannot be used in a transaction";
  let through (w : Write.work) into =
    let changes name = List.exists (fun ((c : collection), _) -> c.name = name) w.touched || (name = o.into && is_merged) in
    if List.exists changes (Views.all_read w reads) then Query.Output.write into (run w) else ignore (run ~into w)
  in
  (match o.how with
   | Merged merging -> writing t ?tx ?pace ?effort ?hint c (fun w c -> Catalog.settle w; through w (Write.merge t.write w c merging))
   | Anew series -> change t ?tx (fun w -> accompanied w ?pace ?effort ?hint (fun w -> Catalog.settle w; through w (Collections.fill t.write w ?series c))));
  []

let through_stages ?written t ?tx ?pace ?effort ?hint ?vars ?sort c stages =
  let vars = vars_of t ?tx c vars in
  let pipeline = Query.Aggregate.compile ~vars ~indexes:(indexes ?tx c) ~from:c.name stages and hint = index_of c hint in
  let run ?into w c =
    Views.check_others ~of_:c w vars stages;
    if Views.is_one w c then from_view t w ~vars ?sort ?into ?written c stages else Reader.aggregate ?most:t.most ~vars ?sort ?into ?written w c pipeline
  in
  match Query.Aggregate.output pipeline with
  | None -> reading t ?tx ?pace ?effort ?hint c (fun w c -> run w c)
  | Some o -> write_out t ?tx ?pace ?effort ?hint o ~reads:(c.name :: Query.Aggregate.others stages) (fun ?into w -> run ?into w c)

let aggregate t = through_stages t

let aggregate_encoded t ?tx ?pace ?effort ?hint ?vars ?sort c stages =
  let all = ref [] in
  let one all (raw : Raw.t) = Limits.check_made raw.size; Raw.document raw :: all in
  let made = through_stages t ?tx ?pace ?effort ?hint ?vars ?sort c stages ~written:(fun batch -> all := List.fold_left one !all batch) in
  List.rev_append !all (List.map Limits.encode_made made)

let aggregate_over t ?tx ?pace ?effort ?(vars = Query.Vars.none) ?behind docs stages =
  let vars = { vars with said = true; meta = Query.Scored.(opened of_records) } in
  let pipeline = Query.Aggregate.compile ~vars ?behind stages in
  let run ?into w = Views.check_others w vars stages; Reader.aggregate_over ?most:t.most ?into w docs pipeline in
  match Query.Aggregate.output pipeline with
  | None -> in_state t ?tx ?pace ?effort (fun w -> run w)
  | Some o -> write_out t ?tx ?pace ?effort o ~reads:(Query.Aggregate.others stages) run

let plan t ?tx ?hint ?min ?max ?vars ?sort ?skip ?limit ?single ?wanted ?facets c selector =
  let vars = vars_of t ?tx c vars in
  let q = query ~unique:(fun () -> known t ?tx c (fun kind _ -> is_unique kind)) ~vars ?sort ?skip ?limit selector in
  reading t ?tx ?hint:(index_of ?min ?max ?collation:vars.collation c hint) c (fun w c ->
      Views.refuse w c;
      match facets with
      | Some facets when Catalog.series w c = None ->
        let find : Query.Aggregate.find = { selector; sort = Option.value ~default:(Bson.Document []) sort; skip = Option.value ~default:0 skip; limit } in
        Reader.plan_facets w c ~vars ~find q facets
      | _ -> Reader.plan w c ?single ?wanted q)

let explain t ?vars ?sort ?limit c selector =
  reading t c (fun w c ->
      let vars = vars_in w c vars in
      let unique c () = is_unique (Catalog.kind w c) in
      if Views.is_one w c then
        let c, pipeline = unfolded w ~vars c (stages_of ?sort ?limit selector) in
        Reader.explain w c (Reader.first ~unique:(unique c) ~vars ?sort:(Option.bind sort natural) (fst (Query.Aggregate.split pipeline)))
      else Reader.explain w c (query ~unique:(unique c) ~vars ?sort ?limit selector))

(* ---- reading in parts -------------------------------------------------------------------------------------- *)

type rest = All | Rest of Reader.rest | Made of Bson.t list (* by a view *) | Nothing

type cursor = {
  engine : t;
  of_ : collection;
  mutable life : int; (* that of the collection when it was read first, and before that none *)
  q : Observer.query;
  only : string list option;
  keep : bool;
  tail : bool;
  raw : bool;
  hint : Catalog.hint option;
  from_view : [ `R | `W ] Catalog.work -> collection -> Bson.t list;
  mutable rest : rest;
}

let cursor engine ?tx ?hint ?min ?max ?vars ?sort ?skip ?limit ?fields ?only ?(tail = false) ?through c selector =
  let vars = vars_of engine ?tx c vars in
  let q = query ~unique:(fun () -> known engine ?tx c (fun kind _ -> is_unique kind)) ~vars ?sort ?skip ?limit ?fields selector in
  let from_view w c = from_view engine w ~vars ?sort:(Option.bind sort natural) c (stages_of ?sort ?skip ?limit ?fields selector) in
  let hint = index_of ?min ?max ?collation:vars.collation c hint in
  let q =
    match through with
    | None -> q
    | Some stages -> { q with scored = q.scored || Query.Aggregate.scored stages; beside = Query.Aggregate.beside stages }
  in
  { engine; of_ = c; life = -1; q; only; keep = Option.is_some through; tail; raw = false; hint; from_view; rest = All }

let raw_buckets engine ?sort c = { (cursor engine ?sort c (Document [])) with raw = true }
let most_raw_bytes = 1024 * 1024

let at_end cursor = cursor.rest = Nothing

let held cursor =
  match cursor.rest with Rest rest -> Reader.held rest | Made docs -> List.fold_left (fun n doc -> n + (4 * Codec.length doc)) 0 docs | All | Nothing -> 0

(* [put] is for the documents of a collection, see {!Reader.next_into}, [made] for those that a view has made, and [encoded] for the
   measurements and the buckets of a time series, all of which it takes. *)
let next_with ?tx ?pace ?effort cursor ~docs ~bytes ~put ~made ~encoded =
  let { engine; of_; q; only; tail; raw; hint; from_view; rest; _ } = cursor in
  let some_of all =
    match Option.map (fun more -> List.concat (List.of_seq more)) (Reader.take ~docs ~put:made (Seq.return all)).more with
    | None | Some [] -> Nothing
    | Some rest -> Made rest
  in
  let read from w of_ =
    if from = None && Views.is_one w of_ then some_of (from_view w of_)
    else
      let rest =
        match Catalog.series w of_ with
        | None -> Reader.next_into ?most:engine.most ~tail w of_ q ~from ~docs ~put
        | Some series when raw ->
          let found, rest = Reader.next_raw w of_ series q ~from ~docs ~bytes:(Int.min bytes most_raw_bytes) in
          List.iter (fun bucket -> encoded (Limits.encode_made bucket)) found;
          rest
        | Some _ when tail -> Query.Refused.refuse 168 "Tailable cursors are not supported in aggregation."
        | Some series -> let found, rest = Reader.next_measured ?most:engine.most ?only w of_ series q ~from ~docs ~bytes in List.iter encoded found; rest
      in
      match rest with None -> Nothing | Some rest -> Rest rest
  in
  let reading f =
    reading engine ?tx ?pace ?effort ?hint of_ (fun w of_ ->
        if cursor.life < 0 then cursor.life <- of_.life
        else if cursor.life <> of_.life then Query.Refused.refuse 175 "the collection was dropped while a cursor was reading it: %s" of_.name;
        f w of_)
  in
  cursor.rest <-
    (match rest with
     | _ when docs <= 0 -> rest
     | Nothing -> Nothing
     | Made made -> some_of made
     | Rest rest -> reading (read (Some rest))
     | All -> reading (read None))

let next_list ?tx ?pace ?effort cursor ~docs ~bytes ~give ~make ~unpack ~size =
  let found = Reader.nothing_listed () in
  let list give = Reader.list found ~bytes ~give ~size in
  next_with ?tx ?pace ?effort cursor ~docs ~bytes ~put:(fun ?score -> list (fun raw -> give ?score raw)) ~made:(list make)
    ~encoded:(fun document -> ignore (Reader.list found ~bytes:max_int ~give:unpack ~size [ document ] ~most:1));
  Reader.all_listed found

let next ?tx ?pace ?effort ?(bytes = max_int) cursor docs =
  let project = Reader.project ~keep:cursor.keep ?only:cursor.only cursor.q and size = ref 0 in
  let give ?score (raw : Raw.t) = size := raw.size; project ?score raw in
  next_list ?tx ?pace ?effort cursor ~docs ~bytes ~give ~make:Fun.id ~unpack:Codec.decode ~size:(fun _ -> !size)

let next_encoded ?tx ?pace ?effort cursor ~docs ~bytes =
  next_list ?tx ?pace ?effort cursor ~docs ~bytes ~give:(Reader.encode cursor.q) ~make:Limits.encode_made ~unpack:Fun.id ~size:String.length

let next_gathered ?tx ?pace ?effort cursor ~docs ~bytes =
  let all = Gathered.create () in
  (* one after the other, so that none waits for the others in the heap *)
  let one encode = fun batch ~most:_ -> match batch with it :: _ -> Bool.to_int (Gathered.put_text all (encode it) ~bytes) | [] -> 0 in
  let put =
    if Reader.is_whole cursor.q then fun ?score:_ batch ~most -> Gathered.put all batch ~most ~bytes
    else
      match Shown.of_query cursor.q with
      | Some shown -> fun ?score:_ batch ~most -> Gathered.pick all shown batch ~most ~bytes
      | None -> let encode = Reader.encode cursor.q in fun ?score -> one (fun raw -> encode ?score raw)
  in
  let encoded document = ignore (Gathered.put_text all document ~bytes:max_int) in
  match next_with ?tx ?pace ?effort cursor ~docs ~bytes ~put ~made:(one Limits.encode_made) ~encoded with
  | () -> Gathered.array all
  | exception e -> Gathered.drop all; raise e

let pass ?tx ?pace ?effort cursor =
  let passed = ref 0 in
  let all batch ~most:_ = let n = List.length batch in passed := !passed + n; n in
  while not (at_end cursor) do
    next_with ?tx ?pace ?effort cursor ~docs:max_int ~bytes:most_raw_bytes ~put:(fun ?score:_ -> all) ~made:all ~encoded:(fun _ -> incr passed)
  done;
  !passed

let on_scan = Way.on_scan

(* ---- waiting for more ----------------------------------------------------------------------------------------- *)

let catch_up t = ignore (store t); tell t (Commits.catch_up t.commits ~newest:(newest t))

let listening t f = ignore (store t); Others.waiting t.others (fun () -> catch_up t; f ())

let wait t bell ~seconds look =
  match look () with None when seconds > 0. -> listening t (fun () -> Bell.wait bell ~seconds look) | found -> found

let await t ?of_ ~seconds look = wait t (match of_ with Some (c : collection) -> c.bell | None -> t.bell) ~seconds look

(* ---- observing ---------------------------------------------------------------------------------------------- *)

let while_observed t (c : collection) begin_ =
  let over = Atomic.make false in
  let leave () = if not (Atomic.exchange over true) then begin Commits.leave t.commits c; Others.leave t.others end in
  ignore (store t);
  Others.listen t.others;
  tell t (Commits.observe t.commits ~newest:(newest t));
  match begin_ () with
  | stop -> fun () -> stop (); leave ()
  | exception e -> leave (); raise e

let observing t c ?settled ?count q tell =
  let c = Catalog.seen t.catalog c in
  let q = Observer.said (vars t c Query.Vars.none).collation q in
  let reading f () =
    let found catalog txn =
      let w = Catalog.work catalog txn and c = Catalog.seen catalog c in
      Views.refuse_to_observe w c;
      (Store.id txn, f w c)
    in
    within t ~using:(fun f -> catch_up t; Commits.read t.commits c f) found
  in
  let read asked =
    let q = Observer.query asked in
    let only = Query.Projection.paths q.projection in
    let found =
      if only = None && not (Observer.looks_beside q) then fun w c -> Reader.copied ?most:t.most w c q
      else let give = Reader.with_beside ?only q in fun w c -> List.to_seq (Reader.find ?most:t.most w c q ~give)
    in
    reading (fun w c -> Seq.map (fun doc -> (Observer.nowhere, doc)) (found w c))
  in
  let alone =
    Option.bind count (fun count ->
        let selector = (Observer.query q).selector in
        if Option.is_some (Query.Matcher.near selector) then None else Some (reading (fun w c -> count (Reader.count w c selector); Seq.empty)))
  in
  let text () = List.find_map (fun (i : Catalog.index) -> if i.ready then i.spec.text else None) c.indexes in
  while_observed t c (fun () -> Live.observe c.live ~text ?settled ?alone ~read q tell)

let observe t c ?settled q tell = observing t c ?settled q tell

let observe_count t c ?collation selector tell =
  let counter = Observer.counter ?collation selector tell in
  observing t c ~settled:counter.settled ~count:counter.begin_with counter.asked counter.move

let watch t c f =
  let c = Catalog.seen t.catalog c in
  reading t c Views.refuse_to_observe;
  while_observed t c (fun () -> let stop = Live.watch c.live f in Commits.from_now t.commits c; stop)
let fence (c : collection) k = Fanout.on_drained (Live.fan c.live) k

(* ---- the catalog ---------------------------------------------------------------------------------------------- *)

let specs (c : collection) = List.map (fun (i : Catalog.index) -> i.shown) c.indexes
let index_names ?unfinished c = List.map (fun (s : Query.Key.spec) -> s.name) (indexes ?unfinished c)
let validation (c : collection) = c.validation
let kind (c : collection) = c.kind
let is_view (c : collection) = match c.kind with View _ -> true | Ordinary | Capped _ | Clustered _ | Series _ -> false
let uuid (c : collection) = c.uuid
let collation (c : collection) = c.collation
let has_images (c : collection) = c.images

let on_id (c : collection) =
  match c.kind with
  | Clustered { name; _ } -> Some (Query.Key.id_in ~name c.collation)
  | Ordinary | Capped _ -> if Place.has_ids c then Some (Query.Key.id_in c.collation) else None
  | View _ | Series _ -> None

let with_the_first (c : collection) others =
  List.length others + match c.kind with Ordinary | Capped _ -> Bool.to_int (Option.is_some (on_id c)) | Clustered _ | Series _ | View _ -> 0

let number_of_indexes ?tx ?unfinished c = with_the_first c (indexes ?tx ?unfinished c)

let storage (c : collection) = c.storage
let options (c : collection) = Create_options.all ?collation:c.collation ?storage:c.storage c.kind ~images:c.images c.validation
let is_made_with c ?collation ?storage ~images validation kind = Bson.same (options c) (Create_options.all ?collation ?storage kind ~images validation)
let at_a_time = 1000

let described = Collections.described

(* long work lets others go on in between *)
let breathe () = if Waiting.in_fiber () then Eio.Fiber.yield ()

exception Elsewhere

(* Another process does not tell which documents it writes. Then each is read and gets its entries in one transaction. *)
let fill_one_by_one t ~pause (c : collection) (index : Catalog.index) =
  let some from w = if List.memq index c.indexes then Some (Entries.fill t.catalog w c index ~from ~most:at_a_time) else None in
  let rec go from =
    match submit t ~alone:false (some from) with
    | Some (Some next) -> pause (); go next
    | Some None -> index.building <- None; true
    | None -> false
  in
  go ""

(* Whether it has all of its entries. If another process has changed the catalog, that was read anew, and this one is not in it any more. *)
let fill t ~pause (c : collection) (index : Catalog.index) =
  let begin_ (w : Write.work) =
    if index.building = None then index.building <- Some (Filling.create ());
    Store.id w.txn
  in
  let since = submit t ~alone:true begin_ in
  (* it stays in this domain, for who writes meanwhile notes in [index.building] what this may have read too early *)
  let read f = in_state t (fun w -> accompanied w ~pace:Query.Pace.now f) in
  let write f = submit t ~alone:true (fun w -> if List.memq index c.indexes && t.elsewhere < since then f w else raise Elsewhere) in
  match Build.fill t.write { read; write; pause } c index with () -> true | exception Elsewhere -> fill_one_by_one t ~pause c index

let tell_of_indexes t w c indexes = Collections.tell_of_indexes t.write w c (List.map (fun (i : Catalog.index) -> i.shown) indexes)

(* ---- built while others write *)

(* the names of those that are built together with one of these *)
let build_of (c : collection) is = List.find_map (fun (of_, names) -> if of_ == c && List.exists is names then Some names else None)

let rec await_builds t c is =
  if build_of c is (Atomic.get t.builds) <> None then begin Query.Pace.now (); Waiting.for_ 0.005; await_builds t c is end

(* Nobody else in this process has to do with these names meanwhile. *)
let rec building t (c : collection) names f =
  let one_of name = List.mem name names in
  await_builds t c one_of;
  let build = (c, names) and others = Atomic.get t.builds in
  let rec forget () = let l = Atomic.get t.builds in if not (Atomic.compare_and_set t.builds l (List.filter (( != ) build) l)) then forget () in
  if build_of c one_of others = None && Atomic.compare_and_set t.builds others (build :: others) then Fun.protect f ~finally:forget
  else building t c names f

let is_like (index : Catalog.index) (i : Catalog.index) = Bson.same (described i.shown) (described index.shown)
let still (c : collection) (index : Catalog.index) = List.find_opt (fun (i : Catalog.index) -> i.ready = index.ready && is_like index i) c.indexes
let unfinished = List.filter (fun (i : Catalog.index) -> not i.ready)

(* what ends whoever makes them, and says nothing of the indexes *)
let is_end = function Eio.Cancel.Cancelled _ | Closed | Query.Refused.Refused ((50 | 11600 | 11601), _) -> true | _ -> false

(* What is left of them goes, and if that cannot be written, as on a full disk, as soon as it can. *)
let rec clear_away ?(wait = 0.05) t c indexes =
  let left () = List.filter_map (still c) indexes in
  let drop w = List.iter (Catalog.drop_index t.catalog w c) (left ()) in
  let names = List.map (fun (i : Catalog.index) -> i.shown.name) indexes in
  let again () = Eio_unix.sleep wait; building t c names (fun () -> clear_away ~wait:(Float.min 10. (2. *. wait)) t c indexes) in
  List.iter (fun (i : Catalog.index) -> i.building <- None) (left ());
  match if left () <> [] then submit t ~alone:true drop with
  | () | (exception (Closed | Store.Disk_failed _)) -> ()
  | exception _ -> if Domain.self () = t.domain && Waiting.in_fiber () then in_background ~sw:t.sw again

(* All of them or none. They are in the log once they can be used. Those that were [begun] by another process stay if this one is to end: that one may be
   at them still, and if it is not, whoever opens the database next goes on. *)
let finish ?(begun = false) t (c : collection) indexes ~is_logged =
  let check (index : Catalog.index) =
    if not (List.exists (is_like index) c.indexes) then Query.Refused.refuse 276 "the index %s was dropped while it was built" index.shown.name
  in
  let pause () = Query.Pace.now (); breathe (); List.iter check indexes in
  let fill_all = List.filter (fill t ~pause c) in
  let rec go filled =
    let use w =
      List.iter check indexes;
      let there = List.filter_map (still c) indexes in
      let left = List.filter (fun i -> not (List.memq i filled)) (unfinished there) in
      if left = [] then begin
        List.iter (Catalog.set_ready t.catalog w c) (unfinished there);
        if is_logged () then tell_of_indexes t w c there
      end;
      left
    in
    match submit t ~alone:true use with [] -> () | left -> go (fill_all left)
  in
  let give_up e =
    if begun && is_end e then List.iter (fun (i : Catalog.index) -> i.building <- None) (List.filter_map (still c) indexes)
    else undisturbed (fun () -> clear_away t c indexes)
  in
  try go (fill_all (unfinished indexes)) with e -> give_up e; raise e

(* Those with these names that another process builds, or had begun when it ended. Who is about to make one in a transaction is waited for. *)
let finish_begun t (c : collection) names ~is_logged =
  let begun () = List.filter (fun (i : Catalog.index) -> List.mem i.shown.name names) (unfinished c.indexes) in
  match if begun () = [] then [] else submit t ~alone:true (fun _ -> begun ()) with
  | [] -> ()
  | indexes -> finish ~begun:true t c indexes ~is_logged

(* the fields whose dates say when a document is over, after how many seconds, and of which documents *)
let expiring (c : collection) =
  let by_index (i : Catalog.index) =
    match (i.shown.expire_after, i.shown.fields) with Some seconds, [ field ] when i.ready -> Some (field.name, seconds, Option.map fst i.shown.partial) | _ -> None
  in
  let by_kind =
    match c.kind with
    | Clustered { expire_after = Some seconds; _ } -> [ ("_id", float_of_int seconds, None) ]
    | Series { time; expire_after = Some seconds; _ } -> [ (time, float_of_int seconds, None) ]
    | _ -> []
  in
  by_kind @ List.filter_map by_index c.indexes

exception Stays

(* What an open transaction has changed stays until the next pass. Others write in between, and all stays if [rule] does not hold any more. *)
let heeded t c rule f =
  let remove w = if List.mem rule (expiring c) then heeding t w f else raise Stays in
  try Some (submit t ~alone:false remove) with Held _ -> None

(* some of them, and whether these were the last *)
let expire_some t c rule old =
  let ids = List.filter_map (fun d -> Bson.get d "_id") (find t c ~limit:at_a_time ~fields:(Bson.doc [ ("_id", Bson.int 1) ]) old) in
  let remove ids =
    let these = Bson.doc [ ("_id", Bson.doc [ ("$in", Bson.array ids) ]) ] in
    heeded t c rule (fun w -> Write.remove t.write w c ~multi:true (Bson.doc [ ("$and", Bson.array [ these; old ]) ]))
  in
  match if ids = [] then Some 0 else remove ids with
  | Some gone -> (gone, List.compare_length_with ids at_a_time < 0)
  | None -> (List.fold_left (fun gone id -> gone + Option.value ~default:0 (remove [ id ])) 0 ids, true)

let expire t =
  let now = Unix.gettimeofday () in
  let expire_by (c : collection) ((field, seconds, of_these) as rule) =
    let before = Int64.of_float ((now -. seconds) *. 1000.) in
    let buckets w = match Catalog.series w c with Some series -> Packing.expire t.write w c series ~before ?of_these () | None -> raise Stays in
    let some () =
      match c.kind with
      | Series _ -> Option.value ~default:(0, true) (heeded t c rule buckets)
      | _ -> expire_some t c rule (Bson.doc [ ("$and", Bson.array (Bson.doc [ (field, Bson.doc [ ("$lt", Date before) ]) ] :: Option.to_list of_these)) ])
    in
    let rec go () =
      let gone, all = some () in
      t.expired <- t.expired + gone;
      if not all then (breathe (); go ())
    in
    try go () with Stays -> ()
  in
  t.passes <- t.passes + 1;
  let pass () =
    (* what another process has changed counts, too *)
    in_state t ignore;
    (* a copy hears what is gone *)
    if not (Oplog.follows t.log) then List.iter (fun c -> List.iter (Hearer.contained (expire_by c)) (expiring c)) (Catalog.all t.catalog)
  in
  Hearer.contained pass ()

type expired = { passes : int; documents : int }

let expired (t : t) = { passes = t.passes; documents = t.expired }

(* Also where nothing expires yet, for who says that it does may be another process, or a transaction that is still open. *)
let watch_expiry t =
  in_background ~sw:t.sw (fun () ->
      while not (Atomic.get t.closed) do
        Eio_unix.sleep 60.;
        if not (Atomic.get t.closed) then expire t
      done)

let is_at_work t = List.exists (fun (c : collection) -> expiring c <> [] || unfinished c.indexes <> []) (Catalog.all t.catalog)

(* What one of those who commit at the same time writes into these, and the states of others that it has read. *)
type part = { into : t list; read : (t * int) list; by : Bson.t option; put : (t -> session) -> unit; seen : unit -> unit }

(* What is refused before anything of it is written takes nothing else with it, as in {!run_together}. If not, each is done by itself. In memory nothing of
   it is there either, for the catalog knows a collection or an index after it is written down, and texts are gathered after their document. Nothing comes
   back as an exception once it is decided, so nothing is done twice. *)
let rec put_together parts =
  let one works { into; by; put; _ } =
    let own = its into works in
    let writes () = sum (fun (_, (w : Write.work)) -> Store.writes w.txn) own in
    let before = writes () in
    match put (fun t -> session t (List.assq t own)); List.iter (fun (_, w) -> Catalog.pack w) own with
    | () -> seal_all ?by own; Ok ()
    | exception e when writes () = before && sum entries own = 0 -> List.iter (fun (_, (w : Write.work)) -> w.late <- []) own; Error e
  in
  match at_once (List.concat_map (fun part -> part.into) parts) (fun works -> List.map (one works) parts) with
  | results, outcome ->
    List.iter (fun part -> part.seen ()) parts;
    let over = lazy (told { outcome with read = outcome.read @ List.concat_map (fun (part : part) -> part.read) parts }) in
    List.map (Result.map (fun () -> over)) results
  | exception e -> ( match parts with [ _ ] -> [ Error e ] | _ -> List.concat_map (fun part -> put_together [ part ]) parts)

(* The next ones can begin while these wait for the disk. *)
let commit_parts parts ~leave =
  let put () = Eio.Cancel.protect (fun () -> put_together parts) in
  let results = locked (List.concat_map (fun part -> part.into) parts) put in
  leave ();
  let result { into; read; _ } over =
    let failed, time = Lazy.force over in
    match List.find_opt (fun (t, _) -> List.memq t into || List.mem_assq t read) failed with Some (_, e) -> Error e | None -> Ok time
  in
  List.map2 (fun part over -> Result.bind over (result part)) parts results

let commits : unit -> (t, part, Clock.time) Jointly.t = Process.once Jointly.none

(* What they have claimed is free as soon as others can see it, and not only when it is on the disk. A commit into one database does not wait for the disk
   while others wait for it, and so it needs no company. *)
let commit_drafts ts ?by ?pace ?(note = fun _ _ -> ()) () =
  let written, others = List.partition (fun (draft, _) -> Draft.has_written draft) (List.map of_draft ts) in
  let bring session (draft, real) =
    let tx = session real in
    Catalog.accompanied (to_write tx).work ?pace (Draft.bring draft);
    note real tx
  in
  let part =
    { into = List.map snd written;
      read = List.map (fun (draft, real) -> (real, Draft.began draft)) others;
      by;
      put = Turns.lent (fun session -> Option.iter (fun pace -> pace ()) pace; List.iter (bring session) written);
      seen = (fun () -> List.iter (fun (draft, _) -> Draft.let_go draft) written; List.iter end_draft ts) }
  in
  let commit () =
    all_open part.into;
    List.iter (fun (draft, _) -> Draft.check_whole draft) (written @ others);
    match part.into with
    | [] -> ()
    | [ _ ] -> ( match commit_parts [ part ] ~leave:ignore with [ Ok time ] -> at time | [ Error e ] -> raise e | _ -> assert false)
    | several -> at (Jointly.go (commits ()) several part commit_parts)
  in
  Fun.protect commit ~finally:(fun () -> List.iter end_draft ts)

let commit_draft t = commit_drafts [ t ]

let size (w : Write.work) c = Option.fold ~none:0 ~some:(Store.entries w.txn) (Catalog.table w c)

let new_ones (c : collection) wanted =
  let there = specs c in
  let add more (spec : Query.Key.spec) = if Query.Key.known spec (more @ there) then more else spec :: more in
  let missing = List.rev (List.fold_left add [] wanted) in
  List.iter Query.Key.check_build missing;
  Query.Key.check_number ~of_:c.name ~before:(with_the_first c (List.filter (fun (s : Query.Key.spec) -> s.name <> Query.Key.id.name) there)) missing;
  missing

let build t ?tx ?pace c wanted ~logged =
  let add w ~few (spec : Query.Key.spec) =
    let at_once = few || spec.unique || tx <> None || Option.is_some t.draft in
    let index = Catalog.add_index t.catalog w c spec ~ready:at_once in
    if at_once then Build.fill t.write (Build.within w) c index;
    index
  in
  let begin_ w =
    Views.refuse w c;
    match new_ones c wanted with
    | [] -> []
    | specs ->
      if logged then ignore (Write.records t.write w c);
      Option.iter (fun series -> List.iter (Packing.refuse_arrays w c series) specs) (Catalog.series w c);
      let size = size w c in
      let made = List.map (add w ~few:(size <= at_a_time)) specs in
      (* where there are no documents change streams hear of each by itself, as from MongoDB *)
      let told = if size = 0 then List.map (fun index -> [ index ]) made else [ made ] in
      if List.for_all (Catalog.usable w) made then begin if logged then List.iter (tell_of_indexes t w c) told; [] end else made
  in
  let is_logged () = logged and at_once = tx <> None || Option.is_some t.draft in
  let make () =
    if new_ones c wanted <> [] then match change t ?tx (fun w -> accompanied w ?pace begin_) with [] -> () | made -> finish t c made ~is_logged
  in
  if new_ones c wanted = [] && unfinished c.indexes = [] then ()
  else if Option.is_some t.draft && not (is_own c) then
    Query.Refused.refuse 263 "Cannot create new indexes on existing collection %s in a multi-document transaction." c.name
  else if at_once then make ()
  else begin
    let names = List.map (fun (s : Query.Key.spec) -> s.name) wanted in
    let finish_begun () = finish_begun t c names ~is_logged in
    (* one that another process has just begun is first seen when this one wants to begin it *)
    building t c names (fun () -> finish_begun (); make (); finish_begun ())
  end

let create_indexes t ?tx ?pace c specs = build t ?tx ?pace c specs ~logged:true

let ensure_index ?partial ?expire_after ?options ?collation:said t ?tx ?pace c ~name ~keys ~unique ~sparse =
  let { Query.Vars.collation; _ } = vars t ?tx c (Query.Vars.collated said Query.Vars.none) in
  create_indexes t ?tx ?pace c [ Query.Key.spec ~name ~unique ~sparse ?partial ?expire_after ?options ?collation ~of_series:(Kind.is_series c.kind) keys ]

(* One that is being built goes together with those that are built with it, and with no others. *)
let check_whole t (c : collection) names =
  let begun = List.map (fun (i : Catalog.index) -> i.shown.name) (unfinished c.indexes) and all_in l = List.for_all (fun name -> List.mem name l) in
  let check name =
    let together = List.filter (fun name -> List.mem name begun) (Option.value ~default:[ name ] (build_of c (String.equal name) (Atomic.get t.builds))) in
    if not (all_in names together && all_in together names) then Query.Refused.refuse 27 "can't drop unfinished index with name: %s" name
  in
  List.iter (fun name -> if List.mem name begun then check name) names

let drop_indexes t ?tx ?names c =
  outside t "dropIndexes";
  Option.iter (check_whole t c) names;
  let goes (spec : Query.Key.spec) = Option.fold ~none:true ~some:(List.mem spec.name) names in
  List.iter (fun spec -> change t ?tx (fun w -> Collections.drop_index t.write w c spec)) (List.filter goes (specs c))

let drop_index t ?tx c ~name = drop_indexes t ?tx ~names:[ name ] c

let drop_collection t ?tx name =
  outside t "drop";
  change t ?tx (fun w -> Option.iter (Collections.drop t.write w) (Catalog.find w name))

let drop_all t =
  outside t "dropDatabase";
  submit t ~alone:true (Collections.drop_all t.write)

let rename_collection t ?tx ?(replace = false) name ~into =
  outside t "renameCollection";
  let into = collection t into in
  if name <> into.name then change t ?tx (fun w -> Collections.rename t.write w name ~replace into)

(* ---- its options ------------------------------------------------------------------------------------- *)

let check_view t ?shown ?collation name view = in_state t (fun w -> Views.check w ?shown ?collation name view)

let alike t ?tx ?pace (c : collection) name ~bytes =
  reading t ?tx ?pace c (fun w c -> Option.fold ~none:([], true) ~some:(fun index -> Reader.alike w c index ~bytes) (Catalog.index_named c name))

let modify t ?tx c options =
  outside t "collMod";
  change t ?tx (fun w -> Collections.modify t.write w c options)

let set_validation t ?tx c v = if not (Bson.same (Validation.all v) (Validation.all c.Catalog.validation)) then modify t ?tx c (Validation.all v)

let create_collection t ?tx ?uuid (c : collection) ?collation ?storage ?validation ?(images = false) ?(kind = Kind.ordinary) () =
  if not (is_own c || Bson.same (Validation.all validation) (Validation.all c.validation)) then outside t "collMod";
  change t ?tx (fun w -> Collections.create t.write w c ?uuid ?collation ?storage validation ~images kind)

let ensure_collation t ?tx (c : collection) spec =
  let wanted = Query.Collation.of_collection spec in
  let has_it w (c : collection) = Catalog.is_there w c && Query.Collation.same wanted c.collation in
  let make w = if not (has_it w c) then Collections.create t.write w c ?collation:wanted None ~images:c.images c.kind in
  if not (reading t ?tx c has_it) then change t ?tx make

let cap t ?tx c ~size =
  outside t "convertToCapped";
  change t ?tx (fun w -> Collections.cap t.write w c ~size)

type sizes = { documents : int; weight : int; exact : bool; bytes : int; index_bytes : (string * int) list }

let sizes t ?tx ?pace c =
  reading t ?tx ?pace c (fun w c ->
      match Catalog.table w c with
      | None -> { documents = 0; weight = 0; exact = true; bytes = 0; index_bytes = [] }
      | Some records ->
        let weight, exact = Reader.weight w c in
        { documents = Store.entries w.txn records; weight; exact; bytes = Store.bytes w.txn records;
          index_bytes = List.map (fun (i : Catalog.index) -> (i.spec.name, Store.bytes w.txn (Catalog.to_read w i))) c.indexes })

let check t ?pace c = reading t ?pace c Check.collection

let rebuild_indexes t ?pace (c : collection) which =
  outside t "reIndex";
  submit t ~alone:true (fun w ->
      Collections.refuse_while_built w c;
      accompanied w ?pace @@ fun w ->
      let again (i : Catalog.index) = if i.ready && which i.spec then Build.fill t.write (Build.within w) c (Catalog.empty_index t.catalog w c i) in
      List.iter again c.indexes)

(* ---- notes -------------------------------------------------------------------------------------------------------- *)

let write_note (w : Write.work) t key v =
  let notes = Lazy.force t.write.notes in
  match v with Some v -> Store.put w.txn notes key v | None -> ignore (Store.del w.txn notes key)

let note t ?tx key v =
  if Option.is_some t.draft then invalid_arg "Engine: a draft has the function [note] of its commit for that";
  match tx with Some tx -> write_note (to_write tx).work t key v | None -> submit t ~alone:false (fun w -> write_note w t key v)
let noted t ?tx key = in_state t ?tx (fun w -> Store.get w.txn (Lazy.force t.write.notes) key)
let notes t f = in_state t (fun w -> List.of_seq (Seq.filter_map (fun (key, v) -> f key v) (Store.entries_of w.txn (Lazy.force t.write.notes) Store.everything)))

(* ---- the log ------------------------------------------------------------------------------------------------------ *)

let log t = Oplog.reach t.log

let keep_log t reach =
  if log t <> reach then
    submit t ~alone:true (fun w ->
        let log, undo = Oplog.keep t.log w.txn reach ~empty:(Catalog.all t.catalog = []) in
        w.log <- log;
        w.undo <- undo :: w.undo;
        Catalog.announce t.catalog w)

let sure t = catch_up t; Commits.sure t.commits

let oplog_last ?tx t = if tx <> None || Option.is_some t.draft then in_state t ?tx (fun w -> Oplog.last t.log w.txn) else (sure t).place

let oplog_saved ?least t =
  catch_up t;
  Option.iter (Commits.wait_for_disk t.commits) least;
  Commits.on_disk t.commits

let oplog_first t = in_state t (fun w -> Oplog.first t.log w.txn)

let oplog_sizes t =
  let documents, bytes = in_state t (fun w -> Oplog.size t.log w.txn) in
  { documents; weight = bytes; exact = true; bytes; index_bytes = [] }

(* A transaction that is just being ended has its time already, and is over in a moment. The next one gets a later time, and may take long: nobody waits
   for that. *)
let settle t time =
  let store = store t in
  let rec wait before = if Store.newest store = before && not (Store.settle store time) then begin Waiting.a_moment (); wait before end in
  if not (Store.settle store time) then wait (Store.newest store)

let oplog_at t time =
  settle t (min time (Clock.now ()));
  in_state t (fun w -> Oplog.at t.log w.txn time)

let oplog_transaction t time = in_state t (fun w -> Oplog.transaction t.log w.txn time)

let oplog_known t ~(upto : Oplog.place) ~now =
  let settled = is_settled t now in
  let { Commits.id; place } = sure t in
  if settled && Store.newest t.store = id && place.lsn <= upto.lsn then max now upto.time else upto.time

let present t =
  let now = Clock.now () in
  if is_settled t now then now else in_state t (fun w -> (Oplog.last t.log w.txn).time)

let time t tx =
  let now = Clock.now () in
  let settled = is_settled t now in
  let last = (oplog_last ~tx t).time in
  if settled && Store.newest t.store = moment tx then max now last else last

let oplog_read t ~after ?upto ?of_ ?bytes most =
  let last = match upto with Some place -> place | None -> oplog_last t in
  let nothing = match of_ with Some c -> Commits.nothing_since t.commits (Catalog.seen t.catalog c) after | None -> false in
  if after >= last.lsn || nothing then Some ([], last)
  else in_state t (fun w -> Oplog.read t.log w.txn ~after ~upto:last.lsn ?ns:(Option.map name of_) ?bytes most)

let apply_command t (e : Oplog.entry) what =
  await_builds t (Catalog.collection t.catalog e.ns) (fun _ -> true);
  (match Bson.get what "createIndexes" with
   | Some (Array specs) ->
     let c = Catalog.collection t.catalog e.ns in
     build t c (List.map (Query.Key.of_description ~of_series:(Kind.is_series c.kind)) specs) ~logged:false
   | _ -> ());
  submit t ~alone:true (fun w -> Collections.replay t.write w e what; w.log <- Oplog.copy t.log w.txn e)

let oplog_follow t = if not (Oplog.follows t.log) then submit t ~alone:true (follow t true)

let oplog_apply t entries =
  oplog_follow t;
  let last = oplog_last t in
  let is_command (e : Oplog.entry) = match e.what with Command _ -> true | Inserted _ | Replaced _ | Changed _ | Measured _ | Deleted -> false in
  let rec go = function
    | [] -> ()
    | { Oplog.what = Command what; _ } as e :: rest -> apply_command t e what; go rest
    | entries ->
      let rec documents all = function e :: rest when not (is_command e) -> documents (e :: all) rest | rest -> (List.rev all, rest) in
      let now, rest = documents [] entries in
      submit t ~alone:true (fun w -> List.iter (Write.replay t.write w) now);
      breathe ();
      go rest
  in
  go (List.filter (fun (e : Oplog.entry) -> e.lsn > last.lsn) entries)

(* ---- opening and closing -------------------------------------------------------------------------------------------- *)

let open_ ~sw ?name ?durability ?map_size ?max_dbs ?query_limit ?above ?log dir =
  Burrow_system.install ();
  let store = Store.open_ ?map_size ?max_dbs ?durability dir in
  let bell = Bell.make ?above () in
  match
    let write = Write.open_ ?log ~bell store in
    (write, Store.read store (fun txn -> if Catalog.fresh write.catalog txn then Store.id txn else -1))
  with
  | exception e -> Store.close store; raise e
  | ({ catalog; log; _ } as write), seen ->
    let ended, ending = Eio.Promise.create () in
    let commits = Commits.make ~bell store catalog log in
    let heard = ref ignore in
    let t =
      { name = Option.value ~default:(Filename.basename dir) name; store; catalog; log; write;
        most = query_limit; sw; domain = Domain.self (); lock = Eio.Mutex.create (); waiting = Atomic.make 0; queue = Eio.Stream.create 4096;
        closed = Atomic.make false; ended; at_the_end = Eio.Switch.null_hook; crowded = false; at_once = 0; seen = Atomic.make seen; elsewhere = 0; turn = Atomic.make 0;
        keeper = Atomic.make `Nobody; commits;
        others = Others.make ~sw store ~heard:(fun () -> !heard ()); bell; held = None; builds = Atomic.make []; passes = 0; expired = 0;
        claims = Claims.none (); drafts = Atomic.make []; latest = Atomic.make None; states = Atomic.make 0; draft = None }
    in
    heard := Hearer.contained (fun () -> catch_up t);
    in_background ~sw (fun () -> Fun.protect (fun () -> write_all t) ~finally:(fun () -> Eio.Promise.resolve ending (); refuse_rest t));
    watch_expiry t;
    (* Indexes that were being built when the process ended. A copy hears of them when the other database has them. *)
    let is_logged () = not (Oplog.follows t.log) in
    let go_on c names = in_background ~sw (fun () -> building t c names (fun () -> finish_begun t c names ~is_logged)) in
    let look (c : collection) = List.iter (fun (i : Catalog.index) -> go_on c [ i.shown.name ]) (unfinished c.indexes) in
    List.iter look (Catalog.all catalog);
    (* a transaction that is still there then has nobody any more who would end it *)
    let close () =
      if not (Atomic.exchange t.closed true) then begin
        Option.iter (fun { it; _ } -> give_up it.work) t.held;
        Store.close t.store;
        List.iter Draft.end_ (Atomic.get t.drafts)
      end
    in
    t.at_the_end <- Eio.Switch.on_release_cancellable sw close;
    t

(* Who has begun it may be the one that closes, and then nobody ends it any more. Whoever is in the middle of doing something with it comes to the end of that before. *)
let rec end_held t =
  match t.held with
  | Some { it = { awaited = false; work; _ }; by; _ } when by = this_thread () ->
    if Store.is_used work.txn then begin Waiting.a_moment (); end_held t end else end_txn t (fun () -> give_up work)
  | _ -> ()

let ended t ~already close_store =
  if Store.is_of_parent t.store || Atomic.exchange t.closed true then already
  else
    (* also if whoever does it is to end: it would stay half closed *)
    Eio.Cancel.protect @@ fun () ->
    end_held t;
    Eio.Stream.add t.queue None;
    Eio.Promise.await t.ended;
    refuse_rest t;
    Others.stop t.others;
    (* who waits for something new finds out *)
    Bell.ring t.bell;
    let there = Eio.Mutex.use_rw ~protect:true t.lock (fun () -> close_store t.store) in
    (* nobody is in them any more *)
    List.iter Draft.end_ (Atomic.get t.drafts);
    (* or a server would keep a little of every database that was ever dropped *)
    Eio.Switch.remove_hook t.at_the_end;
    there

let close t = ended t ~already:() Store.close

(* What is written after that has a number from [next] on, and then the files stay. *)
let destroy t =
  match submit t ~alone:true (fun w -> if Catalog.all t.catalog = [] && log t = None then Some (Store.id w.txn) else None) with
  | Some next -> ended t ~already:false (Store.destroy ~next)
  | None -> false

let backup t ?(compact = true) dir = Store.backup t.store ~dir ~compact
let usage t = Store.usage t.store
let sync t = catch_up t; Commits.sync t.commits
let durability t = Store.durability t.store
