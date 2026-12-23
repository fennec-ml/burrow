exception Other_format = Catalog.Other_format

type collection = Catalog.collection
type updated = Write.updated = { matched : int; modified : int; upserted : Bson.t option }

(* A write that waits. One that changes the catalog, or makes a collection, is given a transaction [alone]: a table cannot be
   opened in a child. *)
type job = Job : { alone : bool; body : Write.work -> 'a; reply : ('a, exn) result -> unit } -> job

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
  mutable others : int; (* and the last that another process has written *)
  turn : int Atomic.t; (* odd while the catalog in memory changes, see [reading] *)
  logged : Eio.Condition.t; (* when there is more in the log *)
  elsewhere : Eio.Condition.t; (* when another process has written *)
  looking : Eio.Mutex.t; (* whoever watches for what other processes write *)
  mutable held : (float * Write.work) option; (* a transaction that somebody has begun, and when *)
  mutable expiring : bool;
}

(* ---- transactions ---------------------------------------------------------------------------------- *)

let rec begin_ t =
  let txn = Store.begin_write t.store in
  if Store.id txn > t.seen + 1 then t.others <- Store.id txn - 1;
  match
    let fresh = Catalog.fresh t.catalog txn in
    if fresh then Oplog.resume t.log txn else Catalog.reload t.catalog txn;
    fresh
  with
  | true -> Catalog.work txn
  | false -> ignore (Store.commit txn); begin_ t
  | exception e -> Store.abort txn; raise e

let give_up (w : Write.work) =
  List.iter (fun undo -> undo ()) w.undo;
  Store.abort w.txn

(* What is left to be done when the lock is free: to wait for the disk, and to tell the observers. Their events go into their
   queues while it is held, so that they come in the order of the commits. *)
type committed = { id : int; fans : Live.news Fanout.t list }

let commit t (w : Write.work) =
  let id =
    match if w.changes <> [] then Oplog.trim t.log w.txn; Store.commit w.txn with
    | id -> id
    | exception e -> give_up w; raise e
  in
  if w.after <> [] then begin
    Atomic.incr t.turn;
    List.iter (fun after -> after ()) (List.rev w.after);
    Atomic.incr t.turn
  end;
  (* one that wrote nothing leaves its number to the next one, whose catalog may be another *)
  if Store.writes w.txn > 0 then begin t.seen <- id; Eio.Condition.broadcast t.logged end;
  let add told ((c : collection), written) =
    if not (Live.is_observed c.live) then told
    else match List.assq_opt c told with Some all -> all := written :: !all; told | None -> (c, ref [ written ]) :: told
  in
  let tell ((c : collection), all) = let fan = Live.fan c.live in Fanout.enqueue fan (Written (id, !all)); fan in
  { id; fans = List.map tell (List.fold_left add [] w.changes) }

(* What [body] writes is there with the rest of the transaction or, if it raises, nothing of it is. *)
let inside (w : Write.work) body =
  let child =
    { (Catalog.work (Store.child w.txn)) with created = w.created; kinds = w.kinds; built = w.built; pace = w.pace; effort = w.effort; hint = w.hint;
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
    w.changes <- child.changes @ w.changes;
    w.undo <- child.undo @ w.undo;
    w.after <- child.after @ w.after;
    v

let apart w (Job { body; reply; _ }) = match inside w body with v -> fun () -> reply (Ok v) | exception e -> fun () -> reply (Error e)

exception Spoilt

(* That has its price, and what is refused is nearly always refused before anything is written: nothing of it is there then. *)
let beside (w : Write.work) (Job { body; reply; _ }) =
  let before = Store.writes w.txn in
  match body w with
  | v -> fun () -> reply (Ok v)
  | exception e when Store.writes w.txn = before -> fun () -> reply (Error e)
  | exception _ -> raise Spoilt

(* If the disk is full, that may be for one of the jobs, and they are done again one by one. *)
let rec run_together t ~how jobs =
  let w = begin_ t in
  match List.map (how w) jobs with
  | exception Spoilt -> give_up w; run_together t ~how:apart jobs
  | exception e -> give_up w; raise e
  | replies -> (
    match commit t w with
    | done_ -> (Some done_, (fun () -> List.iter (fun reply -> reply ()) replies), [])
    | exception _ -> (None, ignore, jobs))

let run_alone t (Job { body; reply; _ }) =
  let w = begin_ t in
  match body w with
  | exception e -> give_up w; (None, (fun () -> reply (Error e)), [])
  | v -> let done_ = commit t w in (Some done_, (fun () -> reply (Ok v)), [])

let in_background ~sw f = Turns.alone (fun () -> Eio.Fiber.fork_daemon ~sw (fun () -> f (); `Stop_daemon))

let lock t =
  Atomic.incr t.waiting;
  Fun.protect (fun () -> Eio.Mutex.lock t.lock) ~finally:(fun () -> Atomic.decr t.waiting)

(* with the lock held, which it gives back before it waits for the disk *)
let rec run t jobs =
  match
    let ((done_, _, _) as result) =
      Fun.protect ~finally:(fun () -> Eio.Mutex.unlock t.lock) (fun () ->
          match jobs with [ job ] -> run_alone t job | _ -> run_together t ~how:beside jobs)
    in
    Option.iter (fun { id; _ } -> Store.confirm t.store id) done_;
    result
  with
  | exception e -> List.iter (fun (Job { reply; _ }) -> reply (Error e)) jobs
  | done_, answer, again ->
    (* in a fiber of their own, for an observer may write, and this one may have to do it *)
    (match done_ with
     | Some { fans = _ :: _ as fans; _ } -> in_background ~sw:t.sw (fun () -> List.iter Fanout.pump fans)
     | _ -> ());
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
  match result with Ok v -> v | Error e -> raise e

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

let index_of ?min ?max (c : collection) hint =
  if hint = None && not (min = None && max = None) then
    Query.Refused.refuse 291 "When using min()/max() a hint of which index to use must be provided";
  Option.map (fun index -> { Catalog.on = c.name; index; min; max }) hint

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

let commit_txn t = function
  | Writing w ->
    going_on w.txn;
    let { id; fans } = end_txn t (fun () -> Eio.Cancel.protect (fun () -> commit t w)) in
    Eio.Cancel.protect (fun () -> Store.confirm t.store id);
    Turns.alone (fun () -> List.iter Fanout.pump fans)
  | Reading { at; _ } -> Store.end_read t.store at

let abort_txn t = function
  | Writing w -> if not (Store.is_over w.txn) then end_txn t (fun () -> give_up w)
  | Reading { at; _ } -> Store.end_read t.store at

let moment = function Writing w -> Store.id w.txn - 1 | Reading { at; _ } -> Store.id at
let transaction_held_for t = Option.map (fun (since, _) -> Unix.gettimeofday () -. since) t.held
let others_wait t = Atomic.get t.waiting > 0 || Eio.Stream.length t.queue > 0

(* What a reader finds in memory has to fit the state that it sees on disk. Its number tells whether the catalog there is
   the one that was last known, and [turn] whether that changed meanwhile, which another domain may do. *)
let rec reading t ?tx ?pace ?effort ?hint (f : [ `R | `W ] Catalog.work -> 'a) : 'a =
  if Atomic.get t.closed then raise Closed;
  let f w = accompanied w ?pace ?effort ?hint f in
  match tx with
  | Some (Writing w) -> going_on w.txn; f (w :> [ `R | `W ] Catalog.work)
  | Some (Reading { at; turn }) -> (
    going_on at;
    let as_it_was () = Atomic.get t.turn = turn in
    match if as_it_was () then Some (Store.go_on t.store at (fun txn -> f (Catalog.work (txn :> [ `R | `W ] Store.txn)))) else None with
    | Some x when as_it_was () -> x
    | exception e when as_it_was () -> raise e
    | _ -> Query.Refused.refuse 246 "a collection or an index has changed since the snapshot was made")
  | None -> (
    let turn = Atomic.get t.turn in
    let undisturbed () = turn land 1 = 0 && Atomic.get t.turn = turn in
    let once txn =
      if Store.id txn = t.seen || Catalog.fresh t.catalog txn then Some (f (Catalog.work (txn :> [ `R | `W ] Store.txn))) else None
    in
    match if undisturbed () then Store.read t.store once else None with
    | Some x when undisturbed () -> x
    | exception e when undisturbed () -> raise e
    | _ when not (undisturbed ()) -> Domain.cpu_relax (); reading t f
    | exception _ | Some _ -> reading t f
    | None ->
      (* another process changed the catalog, which the next write transaction reads again *)
      submit t ~alone:true ignore;
      reading t f)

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

let query ?vars ?sort ?skip ?limit ?fields selector = Observer.query ?vars (Backend.query ~selector ?sort ?skip ?limit ?fields ())

let find_and_modify t ?tx ?pace ?effort ?hint ?sort ?(upsert = false) ?filters ?vars ?make_id c selector what =
  let q = query ?vars ?sort selector in
  writing t ?tx ?pace ?effort ?hint:(index_of c hint) c (fun w -> Write.find_and_modify t.write w c q ~upsert ?filters ?vars ?make_id what)

(* ---- reading ---------------------------------------------------------------------------------------------- *)

let natural = function Bson.Document [ ("$natural", _) ] as sort -> Some sort | _ -> None
let stages_of = Query.Aggregate.of_find

let below t ?tx c = reading t ?tx (fun w -> Views.below t.catalog w c)

(* a pipeline over a view is one over the collection below it, with the stages of the view before its own *)
let unfolded t w ?vars c stages =
  let c, below = Views.below t.catalog w c in
  (c, Query.Aggregate.compile ?vars ~indexes:(Reader.indexes w c) (below @ stages))

let from_view t w ?vars ?sort c stages =
  let c, pipeline = unfolded t w ?vars c stages in
  (* an index that was named is one of the collection below *)
  w.hint <- Option.map (fun hint -> { hint with Catalog.on = c.name }) w.hint;
  Reader.aggregate ?most:t.most ?vars ?sort w t.catalog c pipeline

let find t ?tx ?effort ?hint ?sort ?skip ?limit ?fields c selector =
  let q = query ?sort ?skip ?limit ?fields selector in
  reading t ?tx ?effort ?hint:(index_of c hint) (fun w ->
      if Views.is_one w c then from_view t w ?sort:(Option.bind sort natural) c (stages_of ?sort ?skip ?limit ?fields selector)
      else Reader.find ?most:t.most w c q ~give:(Reader.project q))

let find_one t ?tx ?sort ?skip ?fields c selector =
  match find t ?tx ?sort ?skip ?fields ~limit:1 c selector with [] -> None | d :: _ -> Some d

let count t ?tx ?pace ?effort ?hint ?most c selector =
  let matcher = Query.Matcher.compile selector in
  let counted docs = Option.value ~default:0 (Option.bind (List.nth_opt docs 0) (fun doc -> Bson.get_int doc "n")) in
  reading t ?tx ?pace ?effort ?hint:(index_of c hint) (fun w ->
      if Views.is_one w c then counted (from_view t w c (stages_of ?limit:most selector @ [ Bson.doc [ ("$count", Bson.str "n") ] ])) else Reader.count w c ?most matcher)

let distinct t ?tx ?pace ?effort ?hint c key selector =
  let matcher = Query.Matcher.compile selector in
  reading t ?tx ?pace ?effort ?hint:(index_of c hint) (fun w ->
      if Views.is_one w c then Query.Distinct.(values (path key)) (List.to_seq (from_view t w c (stages_of selector)))
      else Reader.distinct w c matcher key)

let indexes ?tx (c : collection) =
  match tx with
  | Some (Writing w) -> Reader.indexes w c
  | Some (Reading _) | None -> List.filter_map (fun (i : Catalog.index) -> if i.ready && i.spec.name <> Query.Key.id.name then Some i.spec else None) c.indexes

let write_out t ?tx ?pace ?effort ?hint (o : Query.Output.t) run =
  writing t ?tx ?pace ?effort ?hint (collection t o.into) (fun w -> Write.output t.write w o (run w));
  []

let aggregate t ?tx ?pace ?effort ?hint ?vars ?sort c stages =
  let pipeline = Query.Aggregate.compile ?vars ~indexes:(indexes ?tx c) stages and hint = index_of c hint in
  let run w = if Views.is_one w c then from_view t w ?vars ?sort c stages else Reader.aggregate ?most:t.most ?vars ?sort w t.catalog c pipeline in
  match Query.Aggregate.output pipeline with None -> reading t ?tx ?pace ?effort ?hint run | Some o -> write_out t ?tx ?pace ?effort ?hint o run

let aggregate_over t ?tx ?pace ?effort ?vars docs stages =
  let pipeline = Query.Aggregate.compile ?vars stages in
  let run w = Reader.aggregate_over ?most:t.most w t.catalog docs pipeline in
  match Query.Aggregate.output pipeline with None -> reading t ?tx ?pace ?effort run | Some o -> write_out t ?tx ?pace ?effort o run

let plan t ?tx ?hint ?min ?max ?vars ?sort ?skip ?limit c selector =
  let q = query ?vars ?sort ?skip ?limit selector in
  reading t ?tx ?hint:(index_of ?min ?max c hint) (fun w -> Views.refuse w c; Reader.plan w c q)

let explain t ?sort ?limit c selector =
  reading t (fun w ->
      if Views.is_one w c then
        let c, pipeline = unfolded t w c (stages_of ?sort ?limit selector) in
        Reader.explain w c (Reader.first ?sort:(Option.bind sort natural) (fst (Query.Aggregate.split pipeline)))
      else Reader.explain w c (query ?sort ?limit selector))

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
  let from_view w = from_view engine w ?vars ?sort:(Option.bind sort natural) c (stages_of ?sort ?skip ?limit ?fields selector) in
  { engine; of_ = c; life = c.life; q = query ?vars ?sort ?skip ?limit ?fields selector; tail; hint = index_of ?min ?max c hint; from_view; rest = All }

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
  let give = if cursor.q.projection == Query.Projection.none then Raw.document else fun raw -> Codec.encode (Reader.project cursor.q raw) in
  next_with ?tx ?pace ?effort cursor ~docs ~bytes ~give ~make:Codec.encode ~size:String.length

let on_scan = Way.on_scan

(* ---- observing ---------------------------------------------------------------------------------------------- *)

let observe t (c : collection) q tell =
  let read asked =
    let q = Observer.query asked in
    fun () ->
      reading t (fun w ->
          Views.refuse w c;
          (Store.id w.txn, List.map (fun doc -> (Observer.nowhere, doc)) (Reader.find ?most:t.most w c q ~give:Raw.decode)))
  in
  Live.observe c.live ~read q tell

let watch (c : collection) f = Live.watch c.live f
let fence (c : collection) k = Fanout.on_drained (Live.fan c.live) k
let observed (c : collection) = Live.is_observed c.live

(* Another process says nothing when it writes, and one of those who wait here looks for all of them. *)
let look_for_others t =
  Eio.Mutex.use_ro t.looking (fun () ->
      let rec look last =
        Eio_unix.sleep 0.02;
        let now = Store.read t.store Store.id in
        if now <> last && now <> t.seen then List.iter Eio.Condition.broadcast [ t.logged; t.elsewhere ];
        look now
      in
      look (-1))

let wait_for_more t (c : collection) ~seconds look =
  let bell = Eio.Condition.create () in
  let ring _ = Eio.Condition.broadcast bell in
  let fan = Live.fan c.live in
  let sub = Fanout.subscribe fan ring in
  let found () = Some (Eio.Condition.loop_no_mutex bell look) and nothing () = Eio_unix.sleep seconds; None in
  let elsewhere () = Eio.Condition.loop_no_mutex t.elsewhere (fun () -> ring (); None) in
  Fun.protect ~finally:(fun () -> Fanout.unsubscribe fan sub) (fun () -> Eio.Fiber.any [ found; nothing; elsewhere; (fun () -> look_for_others t) ])

let await t c ~seconds look = match look () with None when seconds > 0. -> wait_for_more t c ~seconds look | found -> found

(* ---- the catalog ---------------------------------------------------------------------------------------------- *)

let specs (c : collection) = List.map (fun (i : Catalog.index) -> i.spec) c.indexes
let index_names c = List.map (fun (s : Query.Key.spec) -> s.name) (indexes c)
let validation (c : collection) = c.validation
let kind (c : collection) = c.kind
let is_view (c : collection) = match c.kind with View _ -> true | Ordinary | Capped _ | Clustered _ | Series _ -> false
let uuid (c : collection) = c.uuid
let options (c : collection) = Bson.Document (Option.fold ~none:[] ~some:(fun v -> Bson.fields (Validation.options v)) c.validation @ Kind.options c.kind)
let at_a_time = 1000

let command t w name what v = Write.command t.write w name what v
let described spec = Bson.doc (Query.Key.description spec)

let drop_index_in t w (c : collection) name =
  match List.find_opt (fun (i : Catalog.index) -> i.spec.name = name) c.indexes with
  | None -> false
  | Some index -> Catalog.drop_index t.catalog w c index; true

let drop_index_logged t w c (spec : Query.Key.spec) = if drop_index_in t w c spec.name then command t w c.name "dropIndex" (described spec)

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

let fill t (c : collection) (index : Catalog.index) =
  let since = reading t (fun w -> Store.id w.txn) in
  let read f = reading t f in
  let write f = submit t ~alone:true (fun w -> if List.memq index c.indexes && t.others <= since then f w else raise Elsewhere) in
  (* the catalog can have been read anew meanwhile, and this one dropped *)
  let now () = List.find_opt (fun (i : Catalog.index) -> (not i.ready) && Bson.same (described i.spec) (described index.spec)) c.indexes in
  match try Build.fill t.write { store = t.store; read; write; pause = breathe } c index with Elsewhere -> fill_one_by_one t c now with
  | () -> submit t ~alone:true (fun w -> Option.iter (Catalog.set_ready t.catalog w c) (now ()))
  | exception e ->
    submit t ~alone:true (fun w -> drop_index_logged t w c index.spec);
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

let build t ?tx ?pace c spec ~logged =
  if not (Query.Key.known spec (specs c)) then begin
    let made =
      change t ?tx (fun w ->
          Views.refuse w c;
          if Query.Key.known spec (specs c) then None
          else accompanied w ?pace @@ fun w ->
            if logged then ignore (Write.records t.write w c);
            let at_once = spec.unique || tx <> None || few w c in
            let index = Catalog.add_index t.catalog w c spec ~ready:at_once in
            if at_once then Build.fill t.write (Build.within t.store w) c index;
            if logged then command t w c.name "createIndex" (described spec);
            if at_once then None else Some index)
    in
    Option.iter (fill t c) made;
    if spec.expire_after <> None then watch_expiry t
  end

let create_index t ?tx ?pace c spec = build t ?tx ?pace c spec ~logged:true

let ensure_index ?partial ?expire_after ?options t ?tx c ~name ~keys ~unique ~sparse =
  create_index t ?tx c (Query.Key.spec ~name ~unique ~sparse ?partial ?expire_after ?options keys)

let drop_index t ?tx c ~name =
  Option.iter
    (fun spec -> change t ?tx (fun w -> drop_index_logged t w c spec))
    (List.find_opt (fun (s : Query.Key.spec) -> s.name = name) (specs c))

let drop_in t (w : Write.work) name =
  match Catalog.existing ~within:w t.catalog name with
  | None -> false
  | Some c ->
    if observed c then List.iter (fun doc -> Catalog.changed w c ~before:doc ()) (Reader.find w c (query (Bson.doc [])) ~give:Raw.decode);
    Catalog.drop t.catalog w c;
    true

let drop_logged t w name = if drop_in t w name then command t w name "drop" Null
let drop_collection t ?tx name = change t ?tx (fun w -> drop_logged t w name)

let drop_all t =
  submit t ~alone:true (fun w ->
      let all = Catalog.all t.catalog in
      List.iter (fun (c : collection) -> drop_logged t w c.name) all;
      if all <> [] then command t w "" "dropDatabase" Null)

let rename_in t (w : Write.work) name into =
  match Catalog.existing ~within:w t.catalog name with
  | None -> Query.Refused.refuse 26 "Source collection %s does not exist" name
  | Some c when not (List.for_all (Catalog.usable w) c.indexes) ->
    Query.Refused.refuse 117 "an index of %s is being built" name
  | Some c ->
    Views.refuse w c;
    let target = Catalog.collection t.catalog into in
    let docs = if observed c || observed target then Reader.find w c (query (Bson.doc [])) ~give:Raw.decode else [] in
    Catalog.rename t.catalog w c target;
    if observed c then List.iter (fun doc -> Catalog.changed w c ~before:doc ()) docs;
    if observed target then List.iter (fun doc -> Catalog.changed w target ~after:doc ()) docs

let rename_collection t ?tx ?(replace = false) name ~into =
  let c = collection t into in
  if name <> into then
    change t ?tx (fun w ->
        if c.listed && not replace then Query.Refused.refuse 48 "target namespace exists";
        let over = drop_in t w into in
        rename_in t w name into;
        command t w name (if over then "renameOver" else "rename") (String into))

(* ---- its options ------------------------------------------------------------------------------------- *)

let options_of (w : _ Catalog.work) (c : collection) =
  Bson.Document (Option.fold ~none:[] ~some:(fun v -> Bson.fields (Validation.options v)) c.validation @ Kind.options (Catalog.kind w c))

let check_view t ?(shown = Fun.id) name view = reading t (fun w -> Views.check t.catalog w ~shown name view)
let check_if_view t w (c : collection) = function Kind.View view -> Views.check t.catalog w c.name view | _ -> ()

let create_in t (w : Write.work) (c : collection) validation kind =
  check_if_view t w c kind;
  Catalog.set_validation t.catalog w c validation;
  if kind <> Kind.ordinary then Catalog.set_kind t.catalog w c kind;
  let index spec = ignore (Catalog.add_index t.catalog w c spec ~ready:true) in
  match kind with
  | Capped _ when Place.has_ids c -> index Query.Key.id
  | Series { time; meta = Some meta; _ } -> index (Query.Key.spec ~name:(meta ^ "_1_" ^ time ^ "_1") (Bson.doc [ (meta, Int 1); (time, Int 1) ]))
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
  | Some i when not i.ready -> Query.Refused.refuse 117 "the index %s is being built" name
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
  check_if_view t w c kind;
  let index = Option.map (modify_index t w c) (Bson.get options "index") in
  Catalog.set_validation t.catalog w c (Validation.changed c.validation options);
  Catalog.set_kind t.catalog w c kind;
  index

(* what was is for change streams *)
let modify_logged t w (c : collection) options =
  let was = Bson.Document (("uuid", Binary { subtype = 4; data = c.uuid }) :: Bson.fields (options_of w c)) in
  let of_index = Option.fold ~none:[] ~some:(fun was -> [ ("index", was) ]) (modify_in t w c options) in
  Oplog.append t.log w.txn Command ~ns:c.name ~id:Null (Document (Codec.encode (Bson.doc (("modify", options) :: ("was", was) :: of_index))))

let modify t ?tx c options =
  change t ?tx (fun w -> modify_logged t w c options);
  watch_expiry t

let set_validation t ?tx c v = if not (Bson.same (Validation.all v) (Validation.all c.Catalog.validation)) then modify t ?tx c (Validation.all v)

let create_collection t ?tx (c : collection) ?validation ?(kind = Kind.ordinary) () =
  let create w =
    match Catalog.existing ~within:w t.catalog c.name with
    | None ->
      create_in t w c validation kind;
      command t w c.name "create" (options_of w c)
    | Some _ when Bson.same (Document (Kind.options (Catalog.kind w c))) (Document (Kind.options kind)) ->
      if not (Bson.same (Validation.all validation) (Validation.all c.validation)) then modify_logged t w c (Validation.all validation)
    | Some _ -> Query.Refused.refuse 48 "%s already exists, but with different options" c.name
  in
  change t ?tx create;
  watch_expiry t

let cap_in t (w : Write.work) (c : collection) size =
  Views.refuse w c;
  List.iter (Catalog.drop_index t.catalog w c) c.indexes;
  if Place.by_id w c then Capped.take_over t.catalog w c ~size;
  Catalog.set_kind t.catalog w c (Kind.capped size);
  Build.fill t.write (Build.within t.store w) c (Catalog.add_index t.catalog w c Query.Key.id ~ready:true);
  Write.make_room t.write w c

let cap t ?tx c ~size = change t ?tx (fun w -> cap_in t w c size; command t w c.Catalog.name "cap" (Bson.int size))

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

let oplog_last ?tx t = reading t ?tx (fun w -> Oplog.last t.log w.txn)
let oplog_lsn t = (oplog_last t).lsn

(* What is just being written has got its time already. *)
let time t tx =
  let last = (oplog_last ~tx t).time in
  if not (Eio.Mutex.try_lock t.lock) then last
  else
    Fun.protect ~finally:(fun () -> Eio.Mutex.unlock t.lock) (fun () -> if Store.read t.store Store.id = moment tx then Clock.now () else last)

let oplog_floor t = reading t (fun w -> Oplog.first t.log w.txn)
let oplog_at t time = reading t (fun w -> Oplog.at t.log w.txn time)

(* Nobody is told elsewhere of what could still be lost here. *)
let kept t f =
  let id, found = reading t (fun w -> (Store.id w.txn, f w)) in
  Store.confirm t.store id;
  found

let oplog_read t ~after ?ns ?bytes most =
  kept t (fun w -> if Oplog.goes_on t.log w.txn ~after then Some (Oplog.read t.log w.txn ~after ?ns ?bytes most) else None)

let oplog_tail ?bytes t ~from_lsn ~limit = kept t (fun w -> fst (Oplog.read t.log w.txn ~after:{ Oplog.start with lsn = from_lsn } ?bytes limit))
let has_log t = Oplog.kept t.log

let oplog_await t ~after =
  let there () = if Int64.compare (oplog_lsn t) after > 0 then Some () else None in
  if there () = None then Eio.Fiber.first (fun () -> Eio.Condition.loop_no_mutex t.logged there) (fun () -> look_for_others t)

let apply_command t (e : Oplog.entry) =
  let c = Catalog.collection t.catalog e.ns in
  let recorded (w : Write.work) = Oplog.record t.log w.txn e in
  match match e.what with Document doc -> Some (Bson.fields (Codec.decode doc)) | Nothing | Changed _ -> None with
  | Some [ ("createIndex", spec) ] ->
    (* where it came from it was given up as well, and its removal is one of the next entries *)
    (try build t c (Query.Key.of_description spec) ~logged:false with Query.Refused.Refused _ -> ());
    submit t ~alone:false recorded
  | Some [ ("dropIndex", spec) ] ->
    submit t ~alone:true (fun w -> ignore (drop_index_in t w c (Query.Key.of_description spec).name); recorded w)
  | Some [ ("drop", _) ] -> submit t ~alone:true (fun w -> ignore (drop_in t w e.ns); recorded w)
  | Some [ (("rename" | "renameOver"), String into) ] ->
    submit t ~alone:true (fun w -> ignore (drop_in t w into); rename_in t w e.ns into; recorded w)
  | Some [ ("create", options) ] -> submit t ~alone:true (fun w -> create_in t w c (Validation.of_options options) (Kind.of_options options); recorded w)
  | Some (("modify", options) :: _) -> submit t ~alone:true (fun w -> ignore (modify_in t w c options); recorded w)
  | Some [ ("cap", size) ] -> submit t ~alone:true (fun w -> cap_in t w c (int_of_float (Option.get (Bson.as_float size))); recorded w)
  | _ -> submit t ~alone:false recorded

let oplog_apply t entries =
  let last = oplog_lsn t in
  let rec go = function
    | [] -> ()
    | ({ Oplog.op = Command; _ } as e) :: rest -> apply_command t e; go rest
    | entries ->
      let rec documents all = function ({ Oplog.op = Command; _ } :: _ | []) as rest -> (List.rev all, rest) | e :: rest -> documents (e :: all) rest in
      let now, rest = documents [] entries in
      submit t ~alone:true (fun w -> List.iter (Write.replay t.write w) now);
      breathe ();
      go rest
  in
  go (List.filter (fun (e : Oplog.entry) -> Int64.compare e.lsn last > 0) entries)

(* ---- opening and closing -------------------------------------------------------------------------------------------- *)

let open_ ~sw ?durability ?map_size ?max_dbs ?query_limit ?(oplog_keep = 1_000_000) dir =
  Burrow_system.install ();
  let store = Store.open_ ?map_size ?max_dbs ?durability dir in
  match
    let catalog = Catalog.open_ store in
    let log = Oplog.open_ ~keep:oplog_keep store in
    let txn = Store.begin_write store in
    let notes = Store.db txn "_notes" in
    ignore (Store.commit txn);
    (catalog, log, notes)
  with
  | exception e -> Store.close store; raise e
  | catalog, log, notes ->
    let ended, ending = Eio.Promise.create () in
    let t =
      { store; catalog; log; notes; write = { catalog; log }; most = query_limit; sw; domain = Domain.self (); lock = Eio.Mutex.create (); waiting = Atomic.make 0;
        queue = Eio.Stream.create 4096; closed = Atomic.make false; ended; crowded = false; at_once = 0; seen = -1; others = 0; turn = Atomic.make 0;
        logged = Eio.Condition.create (); elsewhere = Eio.Condition.create (); looking = Eio.Mutex.create (); held = None; expiring = false }
    in
    in_background ~sw (fun () -> Fun.protect (fun () -> write_all t) ~finally:(Eio.Promise.resolve ending));
    watch_expiry t;
    (* indexes that were being built when the process ended *)
    List.iter
      (fun (c : collection) ->
        List.iter
          (fun (i : Catalog.index) ->
            if not i.ready then in_background ~sw (fun () -> try fill t c i with Closed | Query.Refused.Refused _ | Store.Full_disk | Store.Disk_failed _ -> ()))
          c.indexes)
      (Catalog.all catalog);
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
    Eio.Mutex.use_rw ~protect:true t.lock (fun () -> close_store t.store)
  end

let close t = ended t ~already:() Store.close

(* What is written after that has a number from [next] on, and then the files stay. *)
let destroy t =
  match submit t ~alone:true (fun w -> if Catalog.all t.catalog = [] then Some (Store.id w.txn) else None) with
  | Some next -> ended t ~already:false (Store.destroy ~next)
  | None -> false

let backup t ?(compact = true) dir = Store.backup t.store ~dir ~compact
let usage t = Store.usage t.store
let sync t = Store.sync t.store
let durability t = Store.durability t.store
