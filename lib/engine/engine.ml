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
  turn : int Atomic.t; (* odd while the catalog in memory changes, see [reading] *)
  logged : Eio.Condition.t; (* when there is more in the log *)
  looking : Eio.Mutex.t; (* whoever watches for what other processes write *)
  mutable held_since : float option;
  mutable expiring : bool;
}

(* ---- transactions ---------------------------------------------------------------------------------- *)

let rec begin_ t =
  let txn = Store.begin_write t.store in
  match
    let fresh = Catalog.fresh t.catalog txn in
    if fresh then Oplog.resume t.log txn else Catalog.reload t.catalog txn;
    fresh
  with
  | true -> Catalog.work txn
  | false -> Store.commit t.store txn; begin_ t
  | exception e -> Store.abort txn; raise e

let give_up (w : Write.work) =
  List.iter (fun undo -> undo ()) w.undo;
  Store.abort w.txn

(* The observers' events go into their queues while the lock is held, so that they come in the order of the commits. *)
let commit t (w : Write.work) =
  let id = Store.id w.txn in
  (match if w.changes <> [] then Oplog.trim t.log w.txn; Store.commit t.store w.txn with
   | () -> ()
   | exception e -> List.iter (fun undo -> undo ()) w.undo; raise e);
  if w.after <> [] then begin
    Atomic.incr t.turn;
    List.iter (fun after -> after ()) (List.rev w.after);
    Atomic.incr t.turn
  end;
  (* one that wrote nothing leaves its number to the next one, whose catalog may be another *)
  if Store.writes w.txn > 0 then begin t.seen <- id; Eio.Condition.broadcast t.logged end;
  let observed = List.filter (fun ((c : collection), _) -> Fanout.count c.fan > 0) (List.rev w.changes) in
  List.iter (fun ((c : collection), change) -> Fanout.enqueue c.fan (id, change)) observed;
  List.fold_left (fun fans ((c : collection), _) -> if List.memq c.fan fans then fans else c.fan :: fans) [] observed

(* What [body] writes is there with the rest of the transaction or, if it raises, nothing of it is. *)
let inside (w : Write.work) body =
  let child = { (Catalog.work (Store.child w.txn)) with created = w.created; built = w.built; pace = w.pace; unchecked = w.unchecked } in
  match body child with
  | exception e -> w.clash <- child.clash; give_up child; raise e
  | v ->
    (match Store.commit_child child.txn ~into:w.txn with
     | () -> ()
     | exception e -> List.iter (fun undo -> undo ()) child.undo; raise e);
    w.created <- child.created;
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

(* The disk is waited for once. If it is full, that may be for one of the jobs, and they are done again one by one. *)
let rec run_together t ~how jobs =
  let w = begin_ t in
  match List.map (how w) jobs with
  | exception Spoilt -> give_up w; run_together t ~how:apart jobs
  | exception e -> give_up w; raise e
  | replies -> (
    match commit t w with
    | fans -> (fans, (fun () -> List.iter (fun reply -> reply ()) replies), [])
    | exception _ -> ([], ignore, jobs))

let lock t =
  Atomic.incr t.waiting;
  Fun.protect (fun () -> Eio.Mutex.lock t.lock) ~finally:(fun () -> Atomic.decr t.waiting)

let run_alone t (Job { body; reply; _ }) =
  let w = begin_ t in
  match body w with
  | exception e -> give_up w; ([], (fun () -> reply (Error e)), [])
  | v -> (
    match commit t w with
    | fans -> (fans, (fun () -> reply (Ok v)), [])
    | exception e -> ([], (fun () -> reply (Error e)), []))

(* with the lock held, which it gives back *)
let rec run t jobs =
  let fans, answer, again =
    match match jobs with [ job ] -> run_alone t job | _ -> run_together t ~how:beside jobs with
    | done_ -> done_
    | exception e -> ([], (fun () -> List.iter (fun (Job { reply; _ }) -> reply (Error e)) jobs), [])
  in
  Eio.Mutex.unlock t.lock;
  (* in a fiber of their own, for an observer may write, and this one may have to do it *)
  if fans <> [] then Eio.Fiber.fork_daemon ~sw:t.sw (fun () -> List.iter Fanout.pump fans; `Stop_daemon);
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
    if not last then write_all t

exception Closed

(* A domain or thread without Eio can ask and write too: it has no fiber to suspend, and looks again. *)
let rec await promise =
  match Eio.Promise.await promise with
  | result -> result
  | exception Effect.Unhandled _ -> if not (Eio.Promise.is_resolved promise) then Unix.sleepf 0.0002; await promise

let in_fiber () = match Eio.Fiber.check () with () -> true | exception Effect.Unhandled _ -> false

(* Whoever finds nobody else writing does it at once, which saves the way through the queue. Where many write they all go
   through it, or the first of them would have the disk to itself each time. *)
let submit t ~alone body =
  if Atomic.get t.closed then raise Closed;
  let result =
    if (not t.crowded) && Domain.self () = t.domain && Eio.Stream.length t.queue = 0 && in_fiber () && Eio.Mutex.try_lock t.lock then begin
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
      Eio.Stream.add t.queue (Some (Job { alone; body; reply = Eio.Promise.resolve resolver }));
      await promise
    end
  in
  match result with Ok v -> v | Error e -> raise e

(* [turn] says whether the catalog is still the one of that moment. *)
type session = Writing of Write.work | Reading of { at : [ `R ] Catalog.work; turn : int }

let to_write = function Writing w -> w | Reading _ -> Query.Refused.refuse 20 "nothing can be written into a snapshot"

let paced (w : _ Catalog.work) pace f =
  if pace = None then f w
  else begin
    let before = w.pace in
    w.pace <- pace;
    Fun.protect (fun () -> f w) ~finally:(fun () -> w.pace <- before)
  end

let writing t ?tx ?pace (c : collection) body =
  let body w = paced w pace body in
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

let begin_writing t =
  lock t;
  match begin_ t with
  | w -> t.held_since <- Some (Unix.gettimeofday ()); Writing w
  | exception e -> Eio.Mutex.unlock t.lock; raise e

(* The catalog in memory has to be the one on disk, as in [reading]. *)
let rec begin_reading t =
  if Atomic.get t.closed then raise Closed;
  let turn = Atomic.get t.turn in
  let txn = Store.begin_read t.store in
  let fresh = turn land 1 = 0 && (Store.id txn = t.seen || Catalog.fresh t.catalog txn) in
  if fresh && Atomic.get t.turn = turn then Reading { at = Catalog.work txn; turn }
  else begin
    Store.end_read t.store txn;
    if Atomic.get t.turn = turn then submit t ~alone:true ignore else Domain.cpu_relax ();
    begin_reading t
  end

let begin_txn ?(snapshot = false) t = if snapshot then begin_reading t else begin_writing t

let end_txn t f =
  Fun.protect f ~finally:(fun () -> t.held_since <- None; Eio.Mutex.unlock t.lock)

let commit_txn t = function
  | Writing w -> List.iter Fanout.pump (end_txn t (fun () -> Eio.Cancel.protect (fun () -> commit t w)))
  | Reading { at; _ } -> Store.end_read t.store at.txn

let abort_txn t = function Writing w -> end_txn t (fun () -> give_up w) | Reading { at; _ } -> Store.end_read t.store at.txn
let moment = function Writing w -> Store.id w.txn - 1 | Reading { at; _ } -> Store.id at.txn
let transaction_held_for t = Option.map (fun since -> Unix.gettimeofday () -. since) t.held_since
let others_wait t = Atomic.get t.waiting > 0 || Eio.Stream.length t.queue > 0

(* What a reader finds in memory has to fit the state that it sees on disk. Its number tells whether the catalog there is
   the one that was last known, and [turn] whether that changed meanwhile, which another domain may do. *)
let rec reading t ?tx ?pace (f : [ `R | `W ] Catalog.work -> 'a) : 'a =
  if Atomic.get t.closed then raise Closed;
  let f w = paced w pace f in
  match tx with
  | Some (Writing w) -> f (w :> [ `R | `W ] Catalog.work)
  | Some (Reading { at; turn }) -> (
    let as_it_was () = Atomic.get t.turn = turn in
    match if as_it_was () then Some (f (at :> [ `R | `W ] Catalog.work)) else None with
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
let insert t ?tx ?make_id c doc = writing t ?tx c (fun w -> Write.insert t.write w c ?make_id doc)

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

let update t ?tx ?pace c ~multi ~upsert ?sort ?filters ?vars ?make_id selector change =
  writing t ?tx ?pace c (fun w -> Write.update t.write w c ~multi ~upsert ?sort ?filters ?vars ?make_id selector change)

let remove t ?tx ?pace ?(multi = true) ?vars c selector = writing t ?tx ?pace c (fun w -> Write.remove t.write w c ~multi ?vars selector)
let query ?vars ?sort ?skip ?limit ?fields selector = Observer.query ?vars (Backend.query ~selector ?sort ?skip ?limit ?fields ())

let find_and_modify t ?tx ?pace ?sort ?(upsert = false) ?filters ?vars ?make_id c selector what =
  let q = query ?vars ?sort selector in
  writing t ?tx ?pace c (fun w -> Write.find_and_modify t.write w c q ~upsert ?filters ?vars ?make_id what)

let find t ?tx ?sort ?skip ?limit ?fields c selector =
  let q = query ?sort ?skip ?limit ?fields selector in
  reading t ?tx (fun w -> Reader.find ?most:t.most w c q ~give:(Reader.project q))

type cursor = { of_ : collection; life : int; q : Observer.query; mutable rest : [ `All | `Rest of Reader.rest | `Nothing ]; engine : t }

let cursor engine ?vars ?sort ?skip ?limit ?fields c selector =
  { of_ = c; life = c.life; q = query ?vars ?sort ?skip ?limit ?fields selector; rest = `All; engine }

let at_end cursor = cursor.rest = `Nothing

let next_with ?tx ?pace cursor ~docs ~bytes ~give ~size =
  let read from =
    let { engine; of_; q; life; _ } = cursor in
    if of_.life <> life then Query.Refused.refuse 175 "the collection was dropped while a cursor was reading it: %s" of_.name;
    let taken, rest = reading engine ?tx ?pace (fun w -> Reader.next ?most:engine.most w of_ q ~from ~docs ~bytes ~give ~size) in
    cursor.rest <- (match rest with None -> `Nothing | Some rest -> `Rest rest);
    taken
  in
  match cursor.rest with `Nothing -> [] | _ when docs <= 0 -> [] | `All -> read None | `Rest rest -> read (Some rest)

let next ?tx ?pace cursor docs = next_with ?tx ?pace cursor ~docs ~bytes:max_int ~give:(Reader.project cursor.q) ~size:(fun _ -> 0)

let next_encoded ?tx ?pace cursor ~docs ~bytes =
  let give = if cursor.q.projection == Query.Projection.none then Raw.document else fun raw -> Codec.encode (Reader.project cursor.q raw) in
  next_with ?tx ?pace cursor ~docs ~bytes ~give ~size:String.length

let find_one t ?tx ?sort ?skip ?fields c selector =
  match find t ?tx ?sort ?skip ?fields ~limit:1 c selector with [] -> None | d :: _ -> Some d

let count t ?tx ?pace c selector =
  let selector = Query.Matcher.compile selector in
  reading t ?tx ?pace (fun w -> Reader.count w c selector)

let distinct t ?tx ?pace c key selector =
  let selector = Query.Matcher.compile selector in
  reading t ?tx ?pace (fun w -> Reader.distinct w c selector key)

let indexes ?tx (c : collection) =
  let usable i = match tx with Some (Writing w) -> Catalog.usable w i | Some (Reading _) | None -> i.Catalog.ready in
  List.filter_map (fun (i : Catalog.index) -> if usable i then Some i.spec else None) c.indexes

let aggregate t ?tx ?pace ?vars c stages =
  let pipeline = Query.Aggregate.compile ?vars ~indexes:(indexes ?tx c) stages in
  let run w = Reader.aggregate ?most:t.most ?vars w t.catalog c pipeline in
  match Query.Aggregate.output pipeline with
  | None -> reading t ?tx ?pace run
  | Some o -> writing t ?tx ?pace (collection t o.into) (fun w -> Write.output t.write w o (run w)); []

let explain t ?sort ?limit c selector = reading t (fun w -> Reader.explain w c (query ?sort ?limit selector))
let on_scan = Reader.on_scan

(* ---- observing ---------------------------------------------------------------------------------------------- *)

(* The observer is registered first and reads then: what it reads has a number, and of what was committed up to that it need
   not hear. *)
let observe_changes t (c : collection) q ~added ~changed ~removed =
  let q = Observer.query q in
  let since = ref max_int in
  let window () =
    reading t (fun w ->
        since := Store.id w.txn;
        Reader.find ?most:t.most w c q ~give:Raw.decode)
  in
  let observer = Observer.create q ~window ~added ~changed ~removed in
  let hear (id, (change : Catalog.change)) = if id > !since then Observer.change observer ~before:change.before ~after:change.after in
  let sub = Fanout.subscribe c.fan ~ready:false hear in
  match Observer.start observer (window ()) with
  | () -> Fanout.ready c.fan sub; fun () -> Fanout.unsubscribe c.fan sub
  | exception e -> Fanout.unsubscribe c.fan sub; raise e

let watch (c : collection) f =
  let tell (_, (change : Catalog.change)) =
    match (change.before, change.after) with
    | None, Some d -> f (Backend.Inserted d)
    | Some _, Some d -> f (Updated d)
    | Some d, None -> Option.iter (fun id -> f (Backend.Removed id)) (Bson.get d "_id")
    | None, None -> ()
  in
  let sub = Fanout.subscribe c.fan ~ready:true tell in
  fun () -> Fanout.unsubscribe c.fan sub

let fence (c : collection) k = Fanout.on_drained c.fan k

(* ---- the catalog ---------------------------------------------------------------------------------------------- *)

let specs (c : collection) = List.map (fun (i : Catalog.index) -> i.spec) c.indexes
let index_names c = List.map (fun (s : Query.Key.spec) -> s.name) (specs c)
let validation (c : collection) = c.validation
let at_a_time = 1000

let command t w name what v = Write.command t.write w name what v
let described spec = Bson.doc (Query.Key.description spec)

let drop_index_in t w (c : collection) name =
  match List.find_opt (fun (i : Catalog.index) -> i.spec.name = name) c.indexes with
  | None -> false
  | Some index -> Catalog.drop_index t.catalog w c index; true

let drop_index_logged t w c (spec : Query.Key.spec) = if drop_index_in t w c spec.name then command t w c.name "dropIndex" (described spec)

(* long work lets others go on in between *)
let breathe () = if in_fiber () then Eio.Fiber.yield ()

let fill t c index =
  let rec go from =
    match submit t ~alone:false (fun w -> if List.memq index c.Catalog.indexes then Write.fill t.write w c index ~from ~most:at_a_time else None) with
    | Some next -> breathe (); go next
    | None -> ()
  in
  match go "" with
  | () -> submit t ~alone:true (fun w -> if List.memq index c.indexes then Catalog.set_ready t.catalog w c index)
  | exception e ->
    submit t ~alone:true (fun w -> drop_index_logged t w c index.spec);
    raise e

let expire t =
  let now = Unix.gettimeofday () in
  List.iter
    (fun (c : collection) ->
      List.iter
        (fun (i : Catalog.index) ->
          match (i.spec.expire_after, i.spec.fields) with
          | Some seconds, [ field ] when i.ready ->
            let limit = Bson.Date (Int64.of_float ((now -. seconds) *. 1000.)) in
            let old = (field.name, Bson.doc [ ("$lt", limit) ]) in
            (* others write in between *)
            let rec go () =
              let found = find t c ~limit:at_a_time ~fields:(Bson.doc [ ("_id", Bson.int 1) ]) (Bson.doc [ old ]) in
              if found <> [] then begin
                let ids = Bson.array (List.filter_map (fun d -> Bson.get d "_id") found) in
                ignore (remove t c (Bson.doc [ ("_id", Bson.doc [ ("$in", ids) ]); old ]));
                if List.compare_length_with found at_a_time = 0 then (breathe (); go ())
              end
            in
            go ()
          | _ -> ())
        c.indexes)
    (Catalog.all t.catalog)

(* begun by the first index that needs it *)
let watch_expiry t =
  let needed = List.exists (fun c -> List.exists (fun (s : Query.Key.spec) -> s.expire_after <> None) (specs c)) (Catalog.all t.catalog) in
  if needed && not t.expiring then begin
    t.expiring <- true;
    Eio.Fiber.fork_daemon ~sw:t.sw (fun () ->
        while not (Atomic.get t.closed) do
          Eio_unix.sleep 60.;
          try if not (Atomic.get t.closed) then expire t with Closed | Store.Full_disk | Query.Refused.Refused _ -> ()
        done;
        `Stop_daemon)
  end

(* what changes the catalog has a transaction to itself, or is part of an open one *)
let change t ?tx body = match tx with Some tx -> body (to_write tx) | None -> submit t ~alone:true body

let build t ?tx ?pace c spec ~logged =
  if not (Query.Key.known spec (specs c)) then begin
    let at_once = spec.unique || tx <> None in
    let made =
      change t ?tx (fun w ->
          if Query.Key.known spec (specs c) then None
          else paced w pace @@ fun w ->
            if logged then ignore (Write.records t.write w c);
            let index = Catalog.add_index t.catalog w c spec ~ready:at_once in
            if at_once then begin
              let rec all from = Option.iter all (Write.fill t.write w c index ~from ~most:at_a_time) in
              all ""
            end;
            if logged then command t w c.name "createIndex" (described spec);
            if at_once then None else Some index)
    in
    Option.iter (fill t c) made;
    if spec.expire_after <> None then watch_expiry t
  end

let create_index t ?tx ?pace c spec = build t ?tx ?pace c spec ~logged:true

let ensure_index ?partial ?expire_after t ?tx c ~name ~keys ~unique ~sparse =
  create_index t ?tx c (Query.Key.spec ~name ~unique ~sparse ?partial ?expire_after keys)

let drop_index t ?tx c ~name =
  Option.iter
    (fun spec -> change t ?tx (fun w -> drop_index_logged t w c spec))
    (List.find_opt (fun (s : Query.Key.spec) -> s.name = name) (specs c))

let set_expiry_in t (w : Write.work) (c : collection) ~name seconds =
  match List.find_opt (fun (i : Catalog.index) -> i.spec.name = name) c.indexes with
  | None -> Query.Refused.refuse 27 "index not found with name [%s]" name
  | Some i when not i.ready -> Query.Refused.refuse 117 "the index %s is being built" name
  | Some i ->
    let same = List.remove_assoc "expireAfterSeconds" (Query.Key.description i.spec) in
    Catalog.set_spec t.catalog w c i (Query.Key.of_description (Document (same @ [ ("expireAfterSeconds", Bson.Float seconds) ])))

let set_expiry t c ~name seconds =
  change t (fun w ->
      set_expiry_in t w c ~name seconds;
      command t w c.Catalog.name "expiry" (Bson.doc [ ("name", String name); ("expireAfterSeconds", Float seconds) ]));
  watch_expiry t

let drop_in t (w : Write.work) name =
  match Catalog.existing ~within:w t.catalog name with
  | None -> false
  | Some c ->
    if Fanout.count c.fan > 0 then
      List.iter (fun d -> w.changes <- (c, { before = Some d; after = None }) :: w.changes) (Reader.find w c (query (Bson.doc [])) ~give:Raw.decode);
    Catalog.drop t.catalog w c;
    true

let drop_logged t w name = if drop_in t w name then command t w name "drop" Null
let drop_collection t name = submit t ~alone:true (fun w -> drop_logged t w name)

let drop_all t =
  submit t ~alone:true (fun w ->
      let all = Catalog.all t.catalog in
      List.iter (fun (c : collection) -> drop_logged t w c.name) all;
      if all <> [] then command t w "" "dropDatabase" Null)

let rename_in t (w : Write.work) name into =
  match Catalog.existing ~within:w t.catalog name with
  | None -> Query.Refused.refuse 26 "Source collection %s does not exist" name
  | Some c when List.exists (fun (i : Catalog.index) -> not i.ready) c.indexes ->
    Query.Refused.refuse 117 "an index of %s is being built" name
  | Some c ->
    let target = Catalog.collection t.catalog into in
    let told (c : collection) = Fanout.count c.fan > 0 in
    let docs = if told c || told target then Reader.find w c (query (Bson.doc [])) ~give:Raw.decode else [] in
    Catalog.rename t.catalog w c target;
    let tell c change = if told c then List.iter (fun d -> w.changes <- (c, change d) :: w.changes) docs in
    tell c (fun d -> { Catalog.before = Some d; after = None });
    tell target (fun d -> { Catalog.before = None; after = Some d })

let rename_collection t ?(replace = false) name ~into =
  let c = collection t into in
  if name <> into then
    submit t ~alone:true (fun w ->
        if c.listed && not replace then Query.Refused.refuse 48 "target namespace exists";
        let over = drop_in t w into in
        rename_in t w name into;
        command t w name (if over then "renameOver" else "rename") (String into))

let set_validation_in t (w : Write.work) what c v =
  Catalog.set_validation t.catalog w c v;
  command t w c.Catalog.name what (Option.fold ~none:Bson.Null ~some:Validation.options v)

let same_validation (c : collection) v = Option.equal Bson.same (Option.map Validation.options c.validation) (Option.map Validation.options v)

let create_collection t ?tx c ?validation () =
  if not (c.Catalog.listed && same_validation c validation) then change t ?tx (fun w -> set_validation_in t w (if c.listed then "validator" else "create") c validation)

let set_validation t ?tx c v = if not (same_validation c v) then change t ?tx (fun w -> set_validation_in t w "validator" c v)

type sizes = { documents : int; weight : int; exact : bool; bytes : int; index_bytes : (string * int) list }

let sizes t ?tx ?pace c =
  reading t ?tx ?pace (fun w ->
      match Catalog.table w c with
      | None -> { documents = 0; weight = 0; exact = true; bytes = 0; index_bytes = [] }
      | Some records ->
        let weight, exact = Reader.weight w c in
        { documents = Store.entries w.txn records; weight; exact; bytes = Store.bytes w.txn records;
          index_bytes = List.map (fun (i : Catalog.index) -> (i.spec.name, Store.bytes w.txn i.table)) c.indexes })

(* ---- notes -------------------------------------------------------------------------------------------------------- *)

let write_note (w : Write.work) t key = function Some v -> Store.put w.txn t.notes key v | None -> ignore (Store.del w.txn t.notes key)
let note t ?tx key v = match tx with Some tx -> write_note (to_write tx) t key v | None -> submit t ~alone:false (fun w -> write_note w t key v)
let noted t ?tx key = reading t ?tx (fun w -> Store.get w.txn t.notes key)
let notes t f = reading t (fun w -> List.of_seq (Seq.filter_map (fun (key, v) -> f key v) (Store.entries_of w.txn t.notes Store.everything)))

(* ---- the log ------------------------------------------------------------------------------------------------------ *)

let oplog_last t = reading t (fun w -> Oplog.last t.log w.txn)
let oplog_lsn t = (oplog_last t).lsn
let oplog_floor t = reading t (fun w -> Oplog.first t.log w.txn)
let oplog_at t time = reading t (fun w -> Oplog.at t.log w.txn time)
let oplog_read t ~after ?ns ?bytes most =
  reading t (fun w -> if Oplog.goes_on t.log w.txn ~after then Some (Oplog.read t.log w.txn ~after ?ns ?bytes most) else None)

let oplog_tail ?bytes t ~from_lsn ~limit = reading t (fun w -> fst (Oplog.read t.log w.txn ~after:{ Oplog.start with lsn = from_lsn } ?bytes limit))
let has_log t = Oplog.kept t.log

(* Another process says nothing when it writes, and one of those who wait here looks for all of them. *)
let look_for_others t =
  Eio.Mutex.use_ro t.looking (fun () ->
      let rec look last =
        Eio_unix.sleep 0.02;
        let now = Store.read t.store Store.id in
        if now <> last && now <> t.seen then Eio.Condition.broadcast t.logged;
        look now
      in
      look (-1))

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
  | Some [ ("expiry", Document [ ("name", String name); (_, Float seconds) ]) ] -> submit t ~alone:true (fun w -> set_expiry_in t w c ~name seconds; recorded w)
  | Some [ ("drop", _) ] -> submit t ~alone:true (fun w -> ignore (drop_in t w e.ns); recorded w)
  | Some [ (("rename" | "renameOver"), String into) ] ->
    submit t ~alone:true (fun w -> ignore (drop_in t w into); rename_in t w e.ns into; recorded w)
  | Some [ (("create" | "validator"), v) ] ->
    submit t ~alone:true (fun w -> Catalog.set_validation t.catalog w c (Validation.of_options v); recorded w)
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
    Store.commit store txn;
    (catalog, log, notes)
  with
  | exception e -> Store.close store; raise e
  | catalog, log, notes ->
    let ended, ending = Eio.Promise.create () in
    let t =
      { store; catalog; log; notes; write = { catalog; log }; most = query_limit; sw; domain = Domain.self (); lock = Eio.Mutex.create (); waiting = Atomic.make 0;
        queue = Eio.Stream.create 4096; closed = Atomic.make false; ended; crowded = false; at_once = 0; seen = -1; turn = Atomic.make 0;
        logged = Eio.Condition.create (); looking = Eio.Mutex.create (); held_since = None; expiring = false }
    in
    Eio.Fiber.fork_daemon ~sw (fun () -> write_all t; Eio.Promise.resolve ending (); `Stop_daemon);
    watch_expiry t;
    (* indexes that were being built when the process ended *)
    List.iter
      (fun (c : collection) ->
        List.iter
          (fun (i : Catalog.index) ->
            if not i.ready then
              Eio.Fiber.fork_daemon ~sw (fun () -> (try fill t c i with Closed | Query.Refused.Refused _ | Store.Full_disk -> ()); `Stop_daemon))
          c.indexes)
      (Catalog.all catalog);
    Eio.Switch.on_release sw (fun () -> if not (Atomic.exchange t.closed true) then Store.close t.store);
    t

let is_closed t = Atomic.get t.closed

let close t =
  if not (Atomic.exchange t.closed true) then begin
    Eio.Stream.add t.queue None;
    Eio.Promise.await t.ended;
    Eio.Mutex.use_rw ~protect:true t.lock (fun () -> Store.close t.store)
  end

let backup t ?(compact = true) dir = Store.backup t.store ~dir ~compact
let usage t = Store.usage t.store
let sync t = Store.sync t.store
