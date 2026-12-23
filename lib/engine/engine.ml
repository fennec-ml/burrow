exception Other_format = Catalog.Other_format

type collection = Catalog.collection
type updated = Write.updated = { matched : int; modified : int; upserted : Bson.t option }

(* A write that waits. One that changes the catalog, or makes a collection, is given a transaction [alone]: a table cannot be
   opened in a child. *)
type job = Job : { alone : bool; body : Write.work -> 'a; reply : ('a * Clock.time, exn) result -> unit } -> job

type t = {
  store : Store.t;
  catalog : Catalog.t;
  log : Oplog.t;
  write : Write.t;
  notes : Store.db;
  most : int option;
  sw : Eio.Switch.t;
  domain : Domain.id; (* where [sw] is *)
  lock : Eio.Mutex.t; (* whoever has a write transaction *)
  waiting : int Atomic.t; (* for the lock *)
  queue : job option Eio.Stream.t;
  closed : bool Atomic.t;
  ended : unit Eio.Promise.t;
  mutable crowded : bool; (* the last batch from the queue had several jobs *)
  mutable at_once : int; (* writes since another fiber could last go on *)
  mutable seen : int; (* the last transaction whose catalog is known to be this one *)
  mutable elsewhere : int; (* and the last that another process has written *)
  turn : int Atomic.t; (* odd while the catalog in memory changes, see [reading] *)
  commits : Commits.t;
  others : Others.t;
  bell : Bell.t; (* when anything was written *)
  mutable held : (float * Write.work) option; (* a transaction that somebody has begun, and when *)
  mutable expiring : bool;
}

(* ---- transactions ---------------------------------------------------------------------------------- *)

let rec begin_ t =
  let txn = Store.begin_write t.store in
  if Store.id txn > t.seen + 1 then t.elsewhere <- Store.id txn - 1;
  match
    let fresh = Store.id txn = t.seen + 1 || Catalog.fresh t.catalog txn in
    if not fresh then begin Catalog.reload t.catalog txn; Oplog.reload t.log txn end;
    fresh
  with
  | true -> Catalog.work ~log:(Oplog.added t.log txn) txn
  | false -> ignore (Store.commit txn); begin_ t
  | exception e -> Store.abort txn; raise e

let give_up (w : Write.work) =
  List.iter (fun undo -> undo ()) w.undo;
  Store.abort w.txn

(* [known]: nobody else has written anything before it that is not known here *)
type committed = { id : int; time : Clock.time; known : bool }

let commit t ?by (w : Write.work) =
  let place, id =
    match
      let place = Oplog.close t.log w.txn ?session:by w.log in
      (place, Store.commit w.txn)
    with
    | done_ -> done_
    | exception e -> give_up w; raise e
  in
  if w.after <> [] then begin
    Atomic.incr t.turn;
    List.iter (fun after -> after ()) (List.rev w.after);
    Atomic.incr t.turn
  end;
  if id = 0 then { id; time = place.time; known = true }
  else begin
    t.seen <- id;
    Oplog.committed t.log ~id place;
    { id; time = place.time; known = Commits.add t.commits { id; place } w.touched }
  end

let lock t =
  Atomic.incr t.waiting;
  Fun.protect (fun () -> Eio.Mutex.lock t.lock) ~finally:(fun () -> Atomic.decr t.waiting)

let in_background ~sw f = Turns.alone (fun () -> Eio.Fiber.fork_daemon ~sw (fun () -> f (); `Stop_daemon))

(* In a fiber of their own, for an observer may write, and this one may have to do it. *)
let tell t news =
  let pump () = List.iter Fanout.pump news in
  if news <> [] then if Domain.self () = t.domain && Waiting.in_fiber () then in_background ~sw:t.sw pump else Turns.alone pump

(* What is left to be done when the lock is free: to wait for the disk, and to tell of it. *)
let after t { id; known; _ } =
  if id > 0 then begin
    let refresh () = lock t; Fun.protect (fun () -> give_up (begin_ t)) ~finally:(fun () -> Eio.Mutex.unlock t.lock) in
    if not known then tell t (Commits.catch_up t.commits ~refresh);
    tell t (Commits.confirm t.commits id);
    Store.ring t.store
  end

(* What [body] writes is there with the rest of the transaction or, if it raises, nothing of it is. *)
let inside (w : Write.work) body =
  let child =
    { (Catalog.work ~log:w.log (Store.child w.txn)) with
      created = w.created; kinds = w.kinds; built = w.built; touched = w.touched; kept = w.kept; pace = w.pace; effort = w.effort; hint = w.hint;
      unchecked = w.unchecked; verbatim = w.verbatim }
  in
  match body child with
  | exception e -> w.clash <- child.clash; give_up child; raise e
  | v ->
    (match Store.commit_child child.txn ~into:w.txn with
     | () -> ()
     | exception e -> give_up child; raise e);
    w.created <- child.created;
    w.kinds <- child.kinds;
    w.built <- child.built;
    w.log <- child.log;
    w.touched <- child.touched;
    w.kept <- child.kept;
    w.undo <- child.undo @ w.undo;
    w.after <- child.after @ w.after;
    v

let apart w (Job { body; reply; _ }) = match inside w body with v -> fun time -> reply (Ok (v, time)) | exception e -> fun _ -> reply (Error e)

exception Spoilt

(* That has its price, and what is refused is nearly always refused before anything is written: nothing of it is there then. *)
let beside (w : Write.work) (Job { body; reply; _ }) =
  let before = Store.writes w.txn in
  match body w with
  | v -> fun time -> reply (Ok (v, time))
  | exception e when Store.writes w.txn = before -> fun _ -> reply (Error e)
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

(* with the lock held, which it gives back before it waits for the disk *)
let rec run t jobs =
  match
    let ((committed, _, _) as result) =
      Fun.protect ~finally:(fun () -> Eio.Mutex.unlock t.lock) (fun () ->
          match jobs with [ job ] -> run_alone t job | _ -> run_together t ~how:beside jobs)
    in
    Option.iter (after t) committed;
    result
  with
  | exception e -> List.iter (fun (Job { reply; _ }) -> reply (Error e)) jobs
  | _, answer, again ->
    answer ();
    List.iter (fun job -> lock t; run t [ job ]) again

let most_together = 1000

(* What is in the queue once the lock is there is one batch: the longer the disk took for the last one, the more it is. *)
let rec write_all t =
  let rec take jobs n =
    match if n = most_together then None else Eio.Stream.take_nonblocking t.queue with
    | None -> (List.rev jobs, None, false)
    | Some None -> (List.rev jobs, None, true)
    | Some (Some (Job { alone = true; _ } as job)) -> (List.rev jobs, Some job, false)
    | Some (Some job) -> take (job :: jobs) (n + 1)
  in
  match Eio.Stream.take t.queue with
  | None -> ()
  | Some (Job { alone; _ } as job) ->
    lock t;
    let jobs, next, last = if alone then ([ job ], None, false) else take [ job ] 1 in
    t.crowded <- List.compare_length_with jobs 1 > 0 || next <> None;
    run t jobs;
    Option.iter (fun job -> lock t; run t [ job ]) next;
    (* those who have waited for the disk together may have more to write, and wait together again *)
    if t.crowded then Eio.Fiber.yield ();
    if not last then write_all t

exception Closed = Store.Closed

(* what comes when nobody takes it any more *)
let rec refuse_rest t =
  match Eio.Stream.take_nonblocking t.queue with
  | Some job -> Option.iter (fun (Job { reply; _ }) -> reply (Error Closed)) job; refuse_rest t
  | None -> ()

let written : Clock.time ref Eio.Fiber.key = Eio.Fiber.create_key ()
let at time = if time > Clock.none && Waiting.in_fiber () then Option.iter (fun last -> last := time) (Eio.Fiber.get written)

(* Whoever finds nobody else writing does it at once, which saves the way through the queue. Where many write they all go
   through it, and so do those who come while somebody waits for the disk: they will wait for it together. *)
let submit t ~alone body =
  if Atomic.get t.closed then raise Closed;
  let free () = (not t.crowded) && Domain.self () = t.domain && Eio.Stream.length t.queue = 0 && not (Store.saving t.store) in
  let result =
    if free () && Waiting.in_fiber () && Eio.Mutex.try_lock t.lock then begin
      let result = ref (Error Closed) in
      Eio.Cancel.protect (fun () ->
          run t [ Job { alone; body; reply = (fun r -> result := r) } ];
          (* without a disk to wait for, a loop of writes would keep all others waiting *)
          t.at_once <- (t.at_once + 1) mod 32;
          if t.at_once = 0 then Eio.Fiber.yield ());
      !result
    end
    else begin
      let promise, resolver = Eio.Promise.create () in
      Eio.Stream.add t.queue (Some (Job { alone; body = Turns.lent body; reply = Eio.Promise.resolve resolver }));
      if Atomic.get t.closed then begin Waiting.await t.ended; refuse_rest t end;
      Waiting.await promise
    end
  in
  match result with Ok (v, time) -> at time; v | Error e -> raise e

(* [turn] says whether the catalog is still the one of that moment. *)
type session = Writing of Write.work | Reading of { at : [ `R ] Store.txn; turn : int }

let going_on txn = if Store.is_over txn then invalid_arg "Engine: this transaction is over"

let to_write = function
  | Writing w -> going_on w.txn; w
  | Reading _ -> Query.Refused.refuse 20 "nothing can be written into a snapshot"

let accompanied (w : _ Catalog.work) ?pace ?effort ?hint f =
  if pace = None && effort = None && hint = None then f w
  else begin
    let set pace effort hint = w.pace <- pace; w.effort <- effort; w.hint <- hint in
    let { Catalog.pace = pace_before; effort = effort_before; hint = hint_before; _ } = w in
    set pace effort hint;
    Fun.protect (fun () -> f w) ~finally:(fun () -> set pace_before effort_before hint_before)
  end

let index_of ?min ?max ?collation (c : collection) hint =
  if hint = None && not (min = None && max = None) then
    Query.Refused.refuse 291 "When using min()/max() a hint of which index to use must be provided";
  Option.map (fun index -> { Catalog.on = c.name; index; min; max; collation }) hint

let writing t ?tx ?pace ?effort ?hint (c : collection) body =
  let body w = Views.refuse w c; accompanied w ?pace ?effort ?hint body in
  match tx with Some tx -> body (to_write tx) | None -> submit t ~alone:(c.records = None) body

let together t ?(alone = false) f = submit t ~alone (fun w -> f (Writing w))
let part tx f = inside (to_write tx) (fun w -> f (Writing w))
let clash tx = (to_write tx).clash
let invalid tx = (to_write tx).invalid

let unchecked tx f =
  let w = to_write tx in
  let before = w.unchecked in
  w.unchecked <- true;
  Fun.protect (fun () -> f tx) ~finally:(fun () -> w.unchecked <- before)

let verbatim tx f =
  let w = to_write tx in
  let before = w.verbatim in
  w.verbatim <- true;
  Fun.protect (fun () -> f tx) ~finally:(fun () -> w.verbatim <- before)

let begin_writing t =
  lock t;
  match begin_ t with
  | w -> t.held <- Some (Unix.gettimeofday (), w); Writing w
  | exception e -> Eio.Mutex.unlock t.lock; raise e

(* The catalog in memory has to be the one on disk, as in [reading]. *)
let rec begin_reading t =
  if Atomic.get t.closed then raise Closed;
  let turn = Atomic.get t.turn in
  let txn = Store.begin_read t.store in
  let fresh = turn land 1 = 0 && (Store.id txn = t.seen || Catalog.fresh t.catalog txn) in
  if fresh && Atomic.get t.turn = turn then Reading { at = txn; turn }
  else begin
    Store.end_read t.store txn;
    if Atomic.get t.turn = turn then submit t ~alone:true ignore else Domain.cpu_relax ();
    begin_reading t
  end

let begin_txn ?(snapshot = false) t = if snapshot then begin_reading t else begin_writing t

let end_txn t f =
  Fun.protect f ~finally:(fun () -> t.held <- None; Eio.Mutex.unlock t.lock)

let commit_txn t ?by = function
  | Writing w ->
    going_on w.txn;
    let committed = end_txn t (fun () -> Eio.Cancel.protect (fun () -> commit t ?by w)) in
    Eio.Cancel.protect (fun () -> after t committed);
    at committed.time
  | Reading { at; _ } -> Store.end_read t.store at

let abort_txn t = function
  | Writing w -> if not (Store.is_over w.txn) then end_txn t (fun () -> give_up w)
  | Reading { at; _ } -> Store.end_read t.store at

let moment = function Writing w -> Store.id w.txn - 1 | Reading { at; _ } -> Store.id at
let transaction_held_for t = Option.map (fun (since, _) -> Unix.gettimeofday () -. since) t.held
let others_wait t = Atomic.get t.waiting > 0 || Eio.Stream.length t.queue > 0

(* What a reader finds in memory has to fit the state that it sees on disk. Its number tells whether the catalog there is
   the one that was last known, and [turn] whether that changed meanwhile, which another domain may do. *)
let rec within t ~using f =
  if Atomic.get t.closed then raise Closed;
  let turn = Atomic.get t.turn in
  let undisturbed () = turn land 1 = 0 && Atomic.get t.turn = turn in
  let once txn = if Store.id txn = t.seen || Catalog.fresh t.catalog txn then Some (f (Catalog.work (txn : [ `R ] Store.txn :> [ `R | `W ] Store.txn))) else None in
  match if undisturbed () then using once else None with
  | Some x when undisturbed () -> x
  | exception e when undisturbed () -> raise e
  | _ when not (undisturbed ()) -> Domain.cpu_relax (); within t ~using f
  | exception _ | Some _ -> within t ~using f
  | None ->
    (* another process changed the catalog, which the next write transaction reads again *)
    submit t ~alone:true ignore;
    within t ~using f

let reading t ?tx ?pace ?effort ?hint (f : [ `R | `W ] Catalog.work -> 'a) : 'a =
  if Atomic.get t.closed then raise Closed;
  let f w = accompanied w ?pace ?effort ?hint f in
  match tx with
  | None -> within t ~using:(Store.read t.store) f
  | Some (Writing w) -> going_on w.txn; f (w :> [ `R | `W ] Catalog.work)
  | Some (Reading { at; turn }) -> (
    going_on at;
    let as_it_was () = Atomic.get t.turn = turn in
    match if as_it_was () then Some (Store.go_on t.store at (fun txn -> f (Catalog.work (txn :> [ `R | `W ] Store.txn)))) else None with
    | Some x when as_it_was () -> x
    | exception e when as_it_was () -> raise e
    | _ -> Query.Refused.refuse 246 "a collection or an index has changed since the snapshot was made")

(* ---- collections and documents -------------------------------------------------------------------------- *)

let collection t name =
  if name = "" || String.length name > 255 || String.contains name '\000' || String.contains name '$' then Query.Refused.refuse 73 "Invalid collection name: %S" name;
  Catalog.collection t.catalog name

let collection_opt t ?tx name =
  match tx with Some (Writing w) -> Catalog.existing ~within:w t.catalog name | Some (Reading _) | None -> Catalog.existing t.catalog name

let collection_names t = List.map (fun (c : collection) -> c.name) (Catalog.all t.catalog)
let name (c : collection) = c.name
let insert t ?tx ?effort ?make_id c doc = writing t ?tx ?effort c (fun w -> Write.insert t.write w c ?make_id doc)

(* a document is refused before anything of it is written, so the others need no transactions of their own *)
let insert_many t ?tx ?(ordered = true) c docs =
  writing t ?tx c (fun w ->
      let rec go = function
        | [] -> []
        | doc :: rest -> (
          match Write.insert t.write w c doc with
          | id -> Ok id :: go rest
          | exception ((Query.Refused.Refused _ | Invalid_argument _) as e) -> if ordered then [ Error e ] else Error e :: go rest)
      in
      go docs)

let update t ?tx ?pace ?effort ?hint c ~multi ~upsert ?sort ?filters ?vars ?make_id selector change =
  writing t ?tx ?pace ?effort ?hint:(index_of c hint) c (fun w -> Write.update t.write w c ~multi ~upsert ?sort ?filters ?vars ?make_id selector change)

let remove t ?tx ?pace ?effort ?hint ?(multi = true) ?vars c selector =
  writing t ?tx ?pace ?effort ?hint:(index_of c hint) c (fun w -> Write.remove t.write w c ~multi ?vars selector)

(* Another process can have made the collection, and only within a transaction it is sure that this is known here. *)
let vars_in w c vars = Views.vars w c (Option.value ~default:Query.Vars.none vars)
let vars t ?tx c vars = reading t ?tx (fun w -> Views.vars w c vars)
let vars_of t ?tx c given = vars t ?tx c (Option.value ~default:Query.Vars.none given)

let query ~vars ?sort ?skip ?limit ?fields selector = Observer.query ~vars (Backend.query ~selector ?sort ?skip ?limit ?fields ())

let find_and_modify t ?tx ?pace ?effort ?hint ?sort ?(upsert = false) ?filters ?vars ?make_id c selector what =
  writing t ?tx ?pace ?effort ?hint:(index_of c hint) c (fun w ->
      let vars = vars_in w c vars in
      Write.find_and_modify t.write w c (query ~vars ?sort selector) ~upsert ?filters ~vars ?make_id what)

(* ---- reading ---------------------------------------------------------------------------------------------- *)

let natural = function Bson.Document [ ("$natural", _) ] as sort -> Some sort | _ -> None
let stages_of = Query.Aggregate.of_find

let below t ?tx c = reading t ?tx (fun w -> Views.below t.catalog w c)

(* a pipeline over a view is one over the collection below it, with the stages of the view before its own *)
let unfolded t w ~vars c stages =
  let c, below = Views.below t.catalog w c in
  (c, Query.Aggregate.compile ~vars ~indexes:(Reader.indexes w c) (below @ stages))

let from_view t w ~vars ?sort c stages =
  let c, pipeline = unfolded t w ~vars c stages in
  (* an index that was named is one of the collection below *)
  w.hint <- Option.map (fun hint -> { hint with Catalog.on = c.name }) w.hint;
  Reader.aggregate ?most:t.most ~vars ?sort w t.catalog c pipeline

let find t ?tx ?effort ?hint ?vars ?sort ?skip ?limit ?fields c selector =
  reading t ?tx ?effort ?hint:(index_of c hint) (fun w ->
      let vars = vars_in w c vars in
      if Views.is_one w c then from_view t w ~vars ?sort:(Option.bind sort natural) c (stages_of ?sort ?skip ?limit ?fields selector)
      else let q = query ~vars ?sort ?skip ?limit ?fields selector in Reader.find ?most:t.most w c q ~give:(Reader.project q))

let find_one t ?tx ?vars ?sort ?skip ?fields c selector =
  match find t ?tx ?vars ?sort ?skip ?fields ~limit:1 c selector with [] -> None | d :: _ -> Some d

let get t ?tx c id = reading t ?tx (fun w -> Reader.get w c id ~give:Raw.document)

let count t ?tx ?pace ?effort ?hint ?most ?vars c selector =
  let counted docs = Option.value ~default:0 (Option.bind (List.nth_opt docs 0) (fun doc -> Bson.get_int doc "n")) in
  reading t ?tx ?pace ?effort ?hint:(index_of c hint) (fun w ->
      let vars = vars_in w c vars in
      if Views.is_one w c then counted (from_view t w ~vars c (stages_of ?limit:most selector @ [ Bson.doc [ ("$count", Bson.str "n") ] ]))
      else Reader.count w c ?most (Query.Matcher.compile ~vars selector))

let distinct t ?tx ?pace ?effort ?hint ?vars c key selector =
  reading t ?tx ?pace ?effort ?hint:(index_of c hint) (fun w ->
      let vars = vars_in w c vars in
      if Views.is_one w c then Query.Distinct.(values ?collation:vars.collation (path key)) (List.to_seq (from_view t w ~vars c (stages_of selector)))
      else Reader.distinct w c ?collation:vars.collation (Query.Matcher.compile ~vars selector) key)

let indexes ?tx (c : collection) =
  match tx with
  | Some (Writing w) -> Reader.indexes w c
  | Some (Reading _) | None -> List.filter_map (fun (i : Catalog.index) -> if i.ready && i.spec.name <> Query.Key.id.name then Some i.spec else None) c.indexes

let write_out t ?tx ?pace ?effort ?hint (o : Query.Output.t) run =
  writing t ?tx ?pace ?effort ?hint (collection t o.into) (fun w -> Write.output t.write w o (run w));
  []

let aggregate t ?tx ?pace ?effort ?hint ?vars ?sort c stages =
  let vars = vars_of t ?tx c vars in
  let pipeline = Query.Aggregate.compile ~vars ~indexes:(indexes ?tx c) stages and hint = index_of c hint in
  let run w = if Views.is_one w c then from_view t w ~vars ?sort c stages else Reader.aggregate ?most:t.most ~vars ?sort w t.catalog c pipeline in
  match Query.Aggregate.output pipeline with None -> reading t ?tx ?pace ?effort ?hint run | Some o -> write_out t ?tx ?pace ?effort ?hint o run

let aggregate_over t ?tx ?pace ?effort ?(vars = Query.Vars.none) docs stages =
  let pipeline = Query.Aggregate.compile ~vars stages in
  let run w = Reader.aggregate_over ?most:t.most ~vars w t.catalog docs pipeline in
  match Query.Aggregate.output pipeline with None -> reading t ?tx ?pace ?effort run | Some o -> write_out t ?tx ?pace ?effort o run

let plan t ?tx ?hint ?min ?max ?vars ?sort ?skip ?limit c selector =
  let vars = vars_of t ?tx c vars in
  let q = query ~vars ?sort ?skip ?limit selector in
  reading t ?tx ?hint:(index_of ?min ?max ?collation:vars.collation c hint) (fun w -> Views.refuse w c; Reader.plan w c q)

let explain t ?vars ?sort ?limit c selector =
  reading t (fun w ->
      let vars = vars_in w c vars in
      if Views.is_one w c then
        let c, pipeline = unfolded t w ~vars c (stages_of ?sort ?limit selector) in
        Reader.explain w c (Reader.first ~vars ?sort:(Option.bind sort natural) (fst (Query.Aggregate.split pipeline)))
      else Reader.explain w c (query ~vars ?sort ?limit selector))

(* ---- reading in parts -------------------------------------------------------------------------------------- *)

type rest = All | Rest of Reader.rest | Made of Bson.t list (* by a view *) | Nothing

type cursor = {
  engine : t;
  of_ : collection;
  life : int;
  q : Observer.query;
  tail : bool;
  hint : Catalog.hint option;
  from_view : [ `R | `W ] Catalog.work -> Bson.t list;
  mutable rest : rest;
}

let cursor engine ?hint ?min ?max ?vars ?sort ?skip ?limit ?fields ?(tail = false) c selector =
  let vars = vars_of engine c vars in
  let from_view w = from_view engine w ~vars ?sort:(Option.bind sort natural) c (stages_of ?sort ?skip ?limit ?fields selector) in
  let hint = index_of ?min ?max ?collation:vars.collation c hint in
  { engine; of_ = c; life = c.life; q = query ~vars ?sort ?skip ?limit ?fields selector; tail; hint; from_view; rest = All }

let at_end cursor = cursor.rest = Nothing

(* [give] is for the documents of a collection, [make] for those that a view has made *)
let next_with ?tx ?pace ?effort cursor ~docs ~bytes ~give ~make ~size =
  let { engine; of_; life; q; tail; hint; from_view; rest } = cursor in
  let some_of made =
    let taken, rest = Reader.take ~docs ~bytes ~give:make ~size (Seq.return made) in
    (List.map snd taken, match List.concat (List.of_seq (Option.value ~default:Seq.empty rest)) with [] -> Nothing | rest -> Made rest)
  in
  let read from w =
    if from = None && Views.is_one w of_ then some_of (from_view w)
    else
      let taken, rest = Reader.next ?most:engine.most ~tail w of_ q ~from ~docs ~bytes ~give ~size in
      (taken, match rest with None -> Nothing | Some rest -> Rest rest)
  in
  let reading f =
    if of_.life <> life then Query.Refused.refuse 175 "the collection was dropped while a cursor was reading it: %s" of_.name;
    reading engine ?tx ?pace ?effort ?hint f
  in
  let taken, rest =
    match rest with
    | _ when docs <= 0 -> ([], rest)
    | Nothing -> ([], Nothing)
    | Made made -> some_of made
    | Rest rest -> reading (read (Some rest))
    | All -> reading (read None)
  in
  cursor.rest <- rest;
  taken

let next ?tx ?pace ?effort cursor docs =
  next_with ?tx ?pace ?effort cursor ~docs ~bytes:max_int ~give:(Reader.project cursor.q) ~make:Fun.id ~size:(fun _ -> 0)

let next_encoded ?tx ?pace ?effort cursor ~docs ~bytes =
  let project = Reader.project cursor.q in
  let give = if cursor.q.projection == Query.Projection.none then Raw.document else fun raw -> Limits.encode_made (project raw) in
  next_with ?tx ?pace ?effort cursor ~docs ~bytes ~give ~make:Limits.encode_made ~size:String.length

let on_scan = Way.on_scan

(* ---- waiting for more ----------------------------------------------------------------------------------------- *)

let store t = if Atomic.get t.closed then raise Closed else t.store
let catch_up t = ignore (store t); tell t (Commits.catch_up t.commits ~refresh:(fun () -> submit t ~alone:true ignore))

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
  tell t (Commits.observe t.commits ~refresh:(fun () -> submit t ~alone:true ignore));
  match begin_ () with
  | stop -> fun () -> stop (); leave ()
  | exception e -> leave (); raise e

let observe t (c : collection) q tell =
  let read asked =
    let q = Observer.query asked in
    let found w =
      Views.refuse w c;
      (Store.id w.Catalog.txn, List.map (fun doc -> (Observer.nowhere, doc)) (Reader.find ?most:t.most w c q ~give:Raw.decode))
    in
    fun () -> within t ~using:(fun f -> catch_up t; Commits.read t.commits f) found
  in
  while_observed t c (fun () -> Live.observe c.live ~read (Observer.said (vars t c Query.Vars.none).collation q) tell)

let watch t (c : collection) f = while_observed t c (fun () -> Live.watch c.live f)
let fence (c : collection) k = Fanout.on_drained (Live.fan c.live) k

(* ---- the catalog ---------------------------------------------------------------------------------------------- *)

let specs (c : collection) = List.map (fun (i : Catalog.index) -> i.spec) c.indexes
let index_names c = List.map (fun (s : Query.Key.spec) -> s.name) (indexes c)
let validation (c : collection) = c.validation
let kind (c : collection) = c.kind
let is_view (c : collection) = match c.kind with View _ -> true | Ordinary | Capped _ | Clustered _ | Series _ -> false
let uuid (c : collection) = c.uuid

let on_id (c : collection) =
  match c.kind with
  | Clustered { name; _ } -> Some (Query.Key.id_in ~name c.collation)
  | Ordinary | Capped _ -> if Place.has_ids c then Some (Query.Key.id_in c.collation) else None
  | View _ | Series _ -> None

let options (c : collection) = Bson.Document (Catalog.options c c.kind)
let at_a_time = 1000

let command t w c what = Write.command t.write w c what
let described (spec : Query.Key.spec) = Bson.doc (Query.Key.description spec)

let drop_index_in t w (c : collection) name =
  match List.find_opt (fun (i : Catalog.index) -> i.spec.name = name) c.indexes with
  | None -> false
  | Some index -> Catalog.drop_index t.catalog w c index; true

let drop_index_logged t w c (spec : Query.Key.spec) = if drop_index_in t w c spec.name then command t w c [ ("dropIndex", described spec) ]

(* long work lets others go on in between *)
let breathe () = if Waiting.in_fiber () then Eio.Fiber.yield ()

exception Elsewhere

(* Another process does not tell which documents it writes. Then each is read and gets its entries in one transaction. *)
let fill_one_by_one t c index =
  let rec go from =
    match submit t ~alone:false (fun w -> Option.bind (index ()) (fun index -> Write.fill t.write w c index ~from ~most:at_a_time)) with
    | Some next -> breathe (); go next
    | None -> ()
  in
  go ""

(* the catalog can have been read anew meanwhile, and this one be dropped, or finished by another process *)
let still (c : collection) (index : Catalog.index) =
  List.find_opt (fun (i : Catalog.index) -> i.ready = index.ready && Bson.same (described i.spec) (described index.spec)) c.indexes

let fill t (c : collection) (index : Catalog.index) =
  let since = reading t (fun w -> Store.id w.txn) in
  let read f = reading t f in
  let write f = submit t ~alone:true (fun w -> if List.memq index c.indexes && t.elsewhere <= since then f w else raise Elsewhere) in
  try Build.fill t.write { store = t.store; read; write; pause = breathe } c index with Elsewhere -> fill_one_by_one t c (fun () -> still c index)

let log_indexes t w c = function
  | [] -> ()
  | indexes -> command t w c [ ("createIndexes", Array (List.map (fun (i : Catalog.index) -> described i.spec) indexes)) ]

(* All of them or none. They are in the log once they can be used. *)
let finish t c indexes ~logged =
  let not_ready = List.filter (fun (i : Catalog.index) -> not i.ready) in
  match List.iter (fill t c) (not_ready indexes) with
  | () ->
    submit t ~alone:true (fun w ->
        let there = List.filter_map (still c) indexes in
        List.iter (Catalog.set_ready t.catalog w c) (not_ready there);
        if logged then log_indexes t w c there)
  | exception e ->
    submit t ~alone:true (fun w -> List.iter (Catalog.drop_index t.catalog w c) (List.filter_map (still c) indexes));
    raise e

(* the fields whose dates say when a document is over, and after how many seconds *)
let expiring (c : collection) =
  let by_index (i : Catalog.index) = match (i.spec.expire_after, i.spec.fields) with Some seconds, [ field ] when i.ready -> Some (field.name, seconds) | _ -> None in
  let by_kind =
    match c.kind with
    | Clustered { expire_after = Some seconds; _ } -> [ ("_id", float_of_int seconds) ]
    | Series { time; expire_after = Some seconds; _ } -> [ (time, float_of_int seconds) ]
    | _ -> []
  in
  by_kind @ List.filter_map by_index c.indexes

let expire t =
  let now = Unix.gettimeofday () in
  let expire_by c (field, seconds) =
    let old = (field, Bson.doc [ ("$lt", Date (Int64.of_float ((now -. seconds) *. 1000.))) ]) in
    (* others write in between *)
    let rec go () =
      let found = find t c ~limit:at_a_time ~fields:(Bson.doc [ ("_id", Bson.int 1) ]) (Bson.doc [ old ]) in
      if found <> [] then begin
        let these = Bson.doc [ ("_id", Bson.doc [ ("$in", Bson.array (List.filter_map (fun d -> Bson.get d "_id") found)) ]) ] in
        ignore (remove t c (Bson.doc [ ("$and", Bson.array [ these; Bson.doc [ old ] ]) ]));
        if List.compare_length_with found at_a_time = 0 then (breathe (); go ())
      end
    in
    go ()
  in
  List.iter (fun c -> List.iter (expire_by c) (expiring c)) (Catalog.all t.catalog)

(* begun by the first collection that needs it *)
let watch_expiry t =
  if (not t.expiring) && List.exists (fun c -> expiring c <> []) (Catalog.all t.catalog) then begin
    t.expiring <- true;
    in_background ~sw:t.sw (fun () ->
        while not (Atomic.get t.closed) do
          Eio_unix.sleep 60.;
          try if not (Atomic.get t.closed) then expire t with Closed | Store.Full_disk | Store.Disk_failed _ | Query.Refused.Refused _ -> ()
        done)
  end

(* what changes the catalog has a transaction to itself, or is part of an open one *)
let change t ?tx body = match tx with Some tx -> body (to_write tx) | None -> submit t ~alone:true body

let few (w : Write.work) c = Option.fold ~none:true ~some:(fun records -> Store.entries w.txn records <= at_a_time) (Catalog.table w c)

let new_ones c wanted =
  let add there (spec : Query.Key.spec) = if Query.Key.known spec (there @ specs c) then there else spec :: there in
  List.rev (List.fold_left add [] wanted)

let build t ?tx ?pace c wanted ~logged =
  let add w ~few (spec : Query.Key.spec) =
    let at_once = few || spec.unique || tx <> None in
    let index = Catalog.add_index t.catalog w c spec ~ready:at_once in
    if at_once then Build.fill t.write (Build.within t.store w) c index;
    index
  in
  let begin_ w =
    Views.refuse w c;
    match new_ones c wanted with
    | [] -> []
    | specs ->
      if logged then ignore (Write.records t.write w c);
      let made = List.map (add w ~few:(few w c)) specs in
      if List.for_all (Catalog.usable w) made then begin if logged then log_indexes t w c made; [] end else made
  in
  if new_ones c wanted <> [] then begin
    ( match change t ?tx (fun w -> accompanied w ?pace begin_) with [] -> () | made -> finish t c made ~logged);
    if List.exists (fun (s : Query.Key.spec) -> s.expire_after <> None) wanted then watch_expiry t
  end

let create_indexes t ?tx ?pace c specs = build t ?tx ?pace c specs ~logged:true

let ensure_index ?partial ?expire_after ?options ?collation:said t ?tx c ~name ~keys ~unique ~sparse =
  let { Query.Vars.collation; _ } = vars t ?tx c (Query.Vars.collated said Query.Vars.none) in
  create_indexes t ?tx c [ Query.Key.spec ~name ~unique ~sparse ?partial ?expire_after ?options ?collation keys ]

let drop_index t ?tx c ~name =
  Option.iter
    (fun spec -> change t ?tx (fun w -> drop_index_logged t w c spec))
    (List.find_opt (fun (s : Query.Key.spec) -> s.name = name) (specs c))

let drop_in t (w : Write.work) (c : collection) =
  Catalog.changed_much w c;
  Catalog.drop t.catalog w c

let existing t w name = Catalog.existing ~within:w t.catalog name

let drop_logged t w c =
  command t w c [ ("drop", Null) ];
  drop_in t w c

let drop_collection t ?tx name = change t ?tx (fun w -> Option.iter (drop_logged t w) (existing t w name))

(* Of what does not keep its documents by itself nobody hears that it goes with the rest. *)
let drop_all t =
  let is_plain (c : collection) = match c.kind with Ordinary | Capped _ | Clustered _ -> true | View _ | Series _ -> false in
  submit t ~alone:true (fun w ->
      let plain, others = List.partition is_plain (Catalog.all t.catalog) in
      List.iter (drop_logged t w) plain;
      List.iter (drop_in t w) others;
      if plain <> [] || others <> [] then Write.command_for_all t.write w [ ("dropDatabase", Null) ])

(* over the one that has the name, if there is one *)
let rename_in t (w : Write.work) (c : collection) (into : collection) =
  Option.iter (drop_in t w) (existing t w into.name);
  Catalog.changed_much w c;
  Catalog.changed_much w into;
  Catalog.rename t.catalog w c into

let uuid_value uuid = Bson.Binary { subtype = 4; data = uuid }

let rename t w ~replace name (into : collection) =
  match existing t w name with
  | None -> Query.Refused.refuse 26 "Source collection %s does not exist" name
  | Some c when not (List.for_all (Catalog.usable w) c.indexes) -> Query.Refused.refuse 117 "an index of %s is being built" name
  | Some c ->
    Views.refuse w c;
    let over =
      match existing t w into.name with
      | Some _ when not replace -> Query.Refused.refuse 48 "target namespace exists"
      | Some target -> [ ("over", uuid_value target.uuid) ]
      | None -> []
    in
    command t w c (("rename", String into.name) :: over);
    rename_in t w c into

let rename_collection t ?tx ?(replace = false) name ~into =
  let into = collection t into in
  if name <> into.name then change t ?tx (fun w -> rename t w ~replace name into)

(* ---- its options ------------------------------------------------------------------------------------- *)

let options_of w (c : collection) = Bson.Document (Catalog.options c (Catalog.kind w c))
let check_view t ?shown ?collation name view = reading t (fun w -> Views.check t.catalog w ?shown ?collation:(Option.bind collation Query.Collation.of_bson) name view)
let check_if_view t w ?collation (c : collection) = function Kind.View view -> Views.check t.catalog w ?collation c.name view | _ -> ()

let create_in t (w : Write.work) (c : collection) ~collation validation ~images kind =
  check_if_view t w ?collation c kind;
  if Option.is_some collation then Catalog.set_collation t.catalog w c collation;
  Catalog.set_validation t.catalog w c validation;
  if images then Catalog.set_images t.catalog w c true;
  if kind <> Kind.ordinary then Catalog.set_kind t.catalog w c kind;
  let index spec = ignore (Catalog.add_index t.catalog w c spec ~ready:true) in
  match kind with
  | Capped _ when Place.has_ids c -> index (Query.Key.id_in collation)
  | Series { time; meta = Some meta; _ } -> index (Query.Key.spec ~name:(meta ^ "_1_" ^ time ^ "_1") ?collation (Bson.doc [ (meta, Int 1); (time, Int 1) ]))
  | Ordinary | View _ | Capped _ | Clustered _ | Series _ -> ()

(* and what was said of it before *)
let index_named (c : collection) name = List.find_opt (fun (i : Catalog.index) -> i.spec.name = name) c.indexes

let alike t ?tx ?pace (c : collection) name ~bytes =
  reading t ?tx ?pace (fun w -> Option.fold ~none:([], true) ~some:(fun index -> Reader.alike w c index ~bytes) (index_named c name))

(* what is said of it, by the names that it is described with *)
let meant = function
  | "unique", on -> [ ("unique", on); ("prepareUnique", Bson.Bool false) ]
  | "forceNonUnique", _ -> [ ("unique", Bson.Bool false) ]
  | change -> [ change ]

let modify_index t (w : Write.work) (c : collection) given =
  let name = Option.value ~default:"" (Bson.get_string given "name") in
  match index_named c name with
  | None -> Query.Refused.refuse 27 "cannot find index %s for ns %s" name c.name
  | Some i when not (Catalog.usable w i) -> Query.Refused.refuse 117 "the index %s is being built" name
  | Some i ->
    let given = List.remove_assoc "name" (Bson.fields given) and described = Query.Key.description i.spec in
    let changes = List.concat_map meant given in
    let same = List.filter (fun (option, _) -> not (List.mem_assoc option changes)) described in
    let spec = Query.Key.of_description (Document (same @ changes)) in
    if spec.unique && (not i.spec.unique) && fst (Reader.alike w c i ~bytes:1) <> [] then
      Query.Refused.refuse 359 "Cannot convert the index to unique. Please resolve conflicting documents before running collMod again.";
    Catalog.set_spec t.catalog w c i spec;
    let was (option, _) =
      match List.assoc_opt option described with
      | None when List.mem option [ "hidden"; "prepareUnique" ] -> Some (option, Bson.Bool false)
      | was -> Option.map (fun v -> (option, v)) was
    in
    Bson.Document (List.filter_map was given)

let modify_in t (w : Write.work) (c : collection) options =
  let kind = Kind.changed (Catalog.kind w c) options in
  check_if_view t w ?collation:c.collation c kind;
  let index = Option.map (modify_index t w c) (Bson.get options "index") in
  Catalog.set_validation t.catalog w c (Validation.changed c.validation options);
  if Bson.get options Catalog.images <> None then Catalog.set_images t.catalog w c (Catalog.has_images options);
  Catalog.set_kind t.catalog w c kind;
  index

(* what was is for change streams *)
let modify_logged t w (c : collection) options =
  ignore (Write.records t.write w c);
  let was = options_of w c in
  let of_index = Option.fold ~none:[] ~some:(fun was -> [ ("indexWas", was) ]) (modify_in t w c options) in
  command t w c ([ ("modify", options); ("was", was) ] @ of_index)

let modify t ?tx c options =
  change t ?tx (fun w -> modify_logged t w c options);
  watch_expiry t

let set_validation t ?tx c v = if not (Bson.same (Validation.all v) (Validation.all c.Catalog.validation)) then modify t ?tx c (Validation.all v)

let create_logged t w (c : collection) ?collation validation ~images kind =
  create_in t w c ~collation validation ~images kind;
  command t w c (("create", options_of w c) :: if Write.uuid w c = "" then [ ("uuid", uuid_value c.uuid) ] else [])

let other_options (c : collection) = Query.Refused.refuse 48 "%s already exists, but with different options" c.name

let create_collection t ?tx (c : collection) ?collation ?validation ?(images = false) ?(kind = Kind.ordinary) () =
  let collation = Option.bind collation Query.Collation.of_bson in
  let is_alike w = Bson.same (Document (Kind.options (Catalog.kind w c))) (Document (Kind.options kind)) && Query.Collation.same collation c.collation in
  let create w =
    if existing t w c.name = None then create_logged t w c ?collation validation ~images kind
    else if not (is_alike w) then other_options c
    else if not (Bson.same (Validation.all validation) (Validation.all c.validation)) then modify_logged t w c (Validation.all validation)
  in
  change t ?tx create;
  watch_expiry t

let ensure_collation t ?tx (c : collection) spec =
  let wanted = Query.Collation.of_bson spec in
  let is_there w = existing t w c.name <> None and has_it () = Query.Collation.same wanted c.collation in
  let give w =
    if not (is_there w) then create_logged t w c ?collation:wanted None ~images:false Kind.ordinary else if not (has_it ()) then other_options c
  in
  if not (reading t ?tx (fun w -> is_there w && has_it ())) then change t ?tx give

let cap_in t (w : Write.work) (c : collection) size =
  Views.refuse w c;
  List.iter (Catalog.drop_index t.catalog w c) c.indexes;
  if Place.by_id w c then Capped.take_over t.catalog w c ~size;
  Catalog.set_kind t.catalog w c (Kind.capped size);
  Build.fill t.write (Build.within t.store w) c (Catalog.add_index t.catalog w c (Query.Key.id_in c.collation) ~ready:true);
  Write.make_room t.write w c

let cap t ?tx c ~size = change t ?tx (fun w -> ignore (Write.records t.write w c); cap_in t w c size; command t w c [ ("cap", Bson.int size) ])

type sizes = { documents : int; weight : int; exact : bool; bytes : int; index_bytes : (string * int) list }

let sizes t ?tx ?pace c =
  reading t ?tx ?pace (fun w ->
      match Catalog.table w c with
      | None -> { documents = 0; weight = 0; exact = true; bytes = 0; index_bytes = [] }
      | Some records ->
        let weight, exact = Reader.weight w c in
        { documents = Store.entries w.txn records; weight; exact; bytes = Store.bytes w.txn records;
          index_bytes = List.map (fun (i : Catalog.index) -> (i.spec.name, Store.bytes w.txn i.table)) c.indexes })

let check t ?pace c = reading t ?pace (fun w -> Check.collection w c)

(* ---- notes -------------------------------------------------------------------------------------------------------- *)

let write_note (w : Write.work) t key = function Some v -> Store.put w.txn t.notes key v | None -> ignore (Store.del w.txn t.notes key)
let note t ?tx key v = match tx with Some tx -> write_note (to_write tx) t key v | None -> submit t ~alone:false (fun w -> write_note w t key v)
let noted t ?tx key = reading t ?tx (fun w -> Store.get w.txn t.notes key)
let notes t f = reading t (fun w -> List.of_seq (Seq.filter_map (fun (key, v) -> f key v) (Store.entries_of w.txn t.notes Store.everything)))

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
let oplog_last ?tx t = match tx with None -> (sure t).place | Some _ -> reading t ?tx (fun w -> Oplog.last t.log w.txn)
let oplog_first t = reading t (fun w -> Oplog.first t.log w.txn)

let settle t time = if not (Store.settle (store t) time) then submit t ~alone:true ignore

let oplog_at t time =
  settle t (min time (Clock.now ()));
  reading t (fun w -> Oplog.at t.log w.txn time)

let oplog_transaction t time = reading t (fun w -> Oplog.transaction t.log w.txn time)

let oplog_settled t ~now =
  let settled = Store.settle (store t) now in
  let { Commits.id; place } = sure t in
  if settled && Store.newest t.store = id then max now place.time else place.time

let present t =
  let now = Clock.now () in
  if Store.settle (store t) now then now else reading t (fun w -> (Oplog.last t.log w.txn).time)

let time t tx =
  let now = Clock.now () in
  let settled = Store.settle (store t) now in
  let last = (oplog_last ~tx t).time in
  if settled && Store.newest t.store = moment tx then max now last else last

let oplog_read t ~after ?of_ ?bytes most =
  let last = oplog_last t in
  let nothing = match of_ with Some c -> Commits.nothing_since t.commits c after | None -> false in
  if after >= last.lsn || nothing then Some ([], last)
  else reading t (fun w -> Oplog.read t.log w.txn ~after ~upto:last.lsn ?ns:(Option.map name of_) ?bytes most)

let apply_command t (e : Oplog.entry) what =
  let c = Catalog.collection t.catalog e.ns in
  let copied (w : Write.work) = w.log <- Oplog.copy t.log w.txn e in
  let change f = submit t ~alone:true (fun w -> f w; copied w) in
  match Bson.fields what with
  | [ ("createIndexes", Array specs) ] -> build t c (List.map Query.Key.of_description specs) ~logged:false; change ignore
  | [ ("dropIndex", spec) ] -> change (fun w -> ignore (drop_index_in t w c (Query.Key.of_description spec).name))
  | [ ("drop", _) ] -> change (fun w -> Option.iter (drop_in t w) (existing t w e.ns))
  | ("rename", String into) :: _ -> change (fun w -> Option.iter (fun c -> rename_in t w c (Catalog.collection t.catalog into)) (existing t w e.ns))
  | ("create", options) :: _ ->
    let uuid = match Bson.get what "uuid" with Some (Binary { data; _ }) -> data | _ -> e.uuid in
    change (fun w ->
        Catalog.set_uuid w c uuid;
        create_in t w c ~collation:(Catalog.collation options) (Validation.of_options options) ~images:(Catalog.has_images options) (Kind.of_options options))
  | ("modify", options) :: _ -> change (fun w -> ignore (modify_in t w c options))
  | [ ("cap", size) ] -> change (fun w -> cap_in t w c (int_of_float (Option.get (Bson.as_float size))))
  | [ ("dropDatabase", _) ] -> change (fun w -> List.iter (drop_in t w) (Catalog.all t.catalog))
  | _ -> change ignore

let oplog_apply t entries =
  let last = oplog_last t in
  let is_command (e : Oplog.entry) = match e.what with Command _ -> true | Inserted _ | Replaced _ | Changed _ | Deleted -> false in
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

let open_ ~sw ?durability ?map_size ?max_dbs ?query_limit ?above ?log dir =
  Burrow_system.install ();
  let store = Store.open_ ?map_size ?max_dbs ?durability dir in
  let bell = Bell.make ?above () in
  match
    let catalog = Catalog.open_ ~bell store in
    let log = Oplog.open_ ?new_with:log store in
    let txn = Store.begin_write store in
    let notes = Store.db txn "_notes" in
    ignore (Store.commit txn);
    (catalog, log, notes)
  with
  | exception e -> Store.close store; raise e
  | catalog, log, notes ->
    let ended, ending = Eio.Promise.create () in
    let commits = Commits.make ~bell store catalog log in
    let heard = ref ignore in
    let t =
      { store; catalog; log; notes; write = { catalog; log }; most = query_limit; sw; domain = Domain.self (); lock = Eio.Mutex.create (); waiting = Atomic.make 0;
        queue = Eio.Stream.create 4096; closed = Atomic.make false; ended; crowded = false; at_once = 0; seen = -1; elsewhere = 0; turn = Atomic.make 0; commits;
        others = Others.make ~sw store ~heard:(fun () -> !heard ()); bell; held = None; expiring = false }
    in
    heard := (fun () -> try catch_up t with Closed -> ());
    in_background ~sw (fun () -> Fun.protect (fun () -> write_all t) ~finally:(Eio.Promise.resolve ending));
    watch_expiry t;
    (* indexes that were being built when the process ended *)
    let go_on c i = try finish t c [ i ] ~logged:true with Closed | Query.Refused.Refused _ | Store.Full_disk | Store.Disk_failed _ -> () in
    let look (c : collection) = List.iter (fun (i : Catalog.index) -> if not i.ready then in_background ~sw (fun () -> go_on c i)) c.indexes in
    List.iter look (Catalog.all catalog);
    (* a transaction that is still there then has nobody any more who would end it *)
    Eio.Switch.on_release sw (fun () -> if not (Atomic.exchange t.closed true) then begin Option.iter (fun (_, w) -> give_up w) t.held; Store.close t.store end);
    t

let is_closed t = Atomic.get t.closed

let ended t ~already close_store =
  if Atomic.exchange t.closed true then already
  else begin
    Eio.Stream.add t.queue None;
    Eio.Promise.await t.ended;
    refuse_rest t;
    Others.stop t.others;
    (* who waits for something new finds out *)
    Bell.ring t.bell;
    Eio.Mutex.use_rw ~protect:true t.lock (fun () -> close_store t.store)
  end

let close t = ended t ~already:() Store.close

(* What is written after that has a number from [next] on, and then the files stay. *)
let destroy t =
  match submit t ~alone:true (fun w -> if Catalog.all t.catalog = [] && log t = None then Some (Store.id w.txn) else None) with
  | Some next -> ended t ~already:false (Store.destroy ~next)
  | None -> false

let backup t ?(compact = true) dir = Store.backup t.store ~dir ~compact
let usage t = Store.usage t.store
let sync t = Store.sync t.store
let durability t = Store.durability t.store
