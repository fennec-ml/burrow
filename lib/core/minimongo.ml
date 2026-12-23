open Query
module Docs = Map.Make (Int)

type doc = Bson.t
type change_op = Insert | Update | Remove
type change = { op : change_op; id : string; place : int; new_doc : doc option; old_doc : doc option }

(* Everything a collection holds, as one value that never changes: a reader takes it and needs no lock, and a transaction
   keeps the old one. A document's number is its place in the order of insertion. *)
type snapshot = {
  docs : doc Docs.t;
  ids : Entries.t;
  next : int;
  version : int;
  indexes : Indexes.t option;
  validator : (Bson.t * Matcher.t) option;
}

type t = { number : int; writing : Mutex.t; state : snapshot Atomic.t; fan : (int * change) Fanout.t; gen_id : unit -> string }

let empty = { docs = Docs.empty; ids = Entries.empty; next = 0; version = 0; indexes = None; validator = None }
let made = Atomic.make 0
let holding state gen_id = { number = Atomic.fetch_and_add made 1; writing = Mutex.create (); state = Atomic.make state; fan = Fanout.create (); gen_id }
let create ?(gen_id = fun () -> Id.random_id ()) () = holding empty gen_id

(* The events go into the queue together with the new state, and out to the observers after the lock. *)
let become t state events =
  let version = state.version + 1 in
  Atomic.set t.state { state with version };
  List.iter (fun e -> Fanout.enqueue t.fan (version, e)) events

let commit t f =
  let result =
    Mutex.protect t.writing (fun () ->
        let state, events, result = f (Atomic.get t.state) in
        become t state events;
        result)
  in
  Fanout.pump t.fan;
  result

let changing t f = commit t (fun s -> (f s, [], ()))

(* ---- indexes ------------------------------------------------------------------ *)

let specs s = Option.fold ~none:[] ~some:Indexes.specs s.indexes

let ensure_index ?partial ?expire_after ?options t ~name ~keys ~unique ~sparse =
  let spec = Key.spec ~name ~unique ~sparse ?partial ?expire_after ?options keys in
  changing t (fun s -> if Key.known spec (specs s) then s else { s with indexes = Some (Indexes.add s.indexes spec (Docs.to_seq s.docs)) })

let drop_index t ~name = changing t (fun s -> { s with indexes = Option.bind s.indexes (fun i -> Indexes.drop i name) })
let indexes t = specs (Atomic.get t.state)
let index_names t = List.map (fun (i : Key.spec) -> i.name) (indexes t)

(* ---- reading --------------------------------------------------------------------- *)

let place_of s id = Entries.find (Key_codec.encode id) s.ids

(* where the documents of these ids are, if a selector says so *)
let rec by_id s (node : Matcher.node) =
  match node with
  | Field ("_id", Eq v) -> Some (Option.to_list (place_of s v))
  | Field ("_id", In (vs, [])) -> Some (List.sort_uniq Int.compare (List.filter_map (place_of s) (Array.to_list vs)))
  | And l -> List.find_map (by_id s) l
  | _ -> None

let look s selector order ~wanted : Indexes.found =
  let stage name () = Bson.doc [ ("stage", Bson.str name) ] in
  match (by_id s (Matcher.node selector), s.indexes) with
  | Some places, _ when not (Sorter.backwards order) ->
    { places = Some (List.to_seq places); sorted = false; exact = false; count = (fun () -> 0); stages = stage "IDHACK" }
  | _, Some indexes -> indexes.find ~ids:s.ids ~doc:(fun at -> Docs.find at s.docs) selector order ~wanted
  | _, None ->
    { places = None; sorted = false; exact = Matcher.is_all selector; count = (fun () -> Entries.size s.ids); stages = stage "COLLSCAN" }

let documents s selector order (found : Indexes.found) =
  let docs =
    match found.places with
    | Some places -> Seq.map (fun at -> (at, Docs.find at s.docs)) places
    | None -> if Sorter.backwards order then Docs.to_rev_seq s.docs else Docs.to_seq s.docs
  in
  if found.exact || Matcher.is_all selector then docs else Seq.filter (fun (_, d) -> Matcher.matches selector d) docs

(* all that match, each document with its place *)
let matching s selector = documents s selector Sorter.none (look s selector Sorter.none ~wanted:max_int)

type cursor = { coll : t; query : Observer.query }

let of_query coll q = { coll; query = Observer.query q }
let find t ?selector ?sort ?skip ?limit ?fields () = of_query t (Backend.query ?selector ?sort ?skip ?limit ?fields ())

let from_near_to_far s ~limit { Matcher.field; centre; others } =
  let nearest = Best.make limit (fun (a, _) (b, _) -> Float.compare a b) and path = Path.parse field in
  let add (at, doc) = let d = fst (Geo.nearest centre path doc) in if Geo.is_in_range centre d then Best.add nearest (d, (at, doc)) in
  Seq.iter add (matching s others);
  Seq.map snd (List.to_seq (Best.list nearest))

(* what a query finds, each document with its place *)
let placed s (q : Observer.query) =
  let wanted = Observer.wanted q in
  let found =
    match Matcher.near q.selector with
    | Some near when Sorter.fields q.order = [] -> from_near_to_far s near ~limit:wanted
    | _ ->
      let way = look s q.selector q.order ~wanted in
      let found = documents s q.selector q.order way in
      if way.sorted || Sorter.fields q.order = [] then found else List.to_seq (Sorter.sort_by ~limit:wanted q.order snd found)
  in
  let found = if q.skip = 0 then found else Seq.drop q.skip found in
  if q.limit = 0 then found else Seq.take q.limit found

let window s cur = Seq.map snd (placed s cur.query)
let query cur = cur.query
let project cur doc = Observer.project cur.query doc
let state cur = Atomic.get cur.coll.state
let rows cur = List.of_seq (placed (state cur) cur.query)
let fetch cur = List.of_seq (Seq.map (project cur) (window (state cur) cur))
let selected cur = matching (state cur) cur.query.selector

let count cur =
  let s = state cur and selector = cur.query.selector in
  let found = look s selector Sorter.none ~wanted:max_int in
  if found.exact then found.count () else Seq.length (documents s selector Sorter.none found)

let is_empty cur = Seq.is_empty (placed (state cur) { cur.query with order = Sorter.none; skip = 0; limit = 1 })
let for_each cur f = List.iter f (fetch cur)
let map cur f = List.map f (fetch cur)
let explain cur = (look (state cur) cur.query.selector cur.query.order ~wanted:(Observer.wanted cur.query)).stages ()
let first cur = Option.map (fun (d, _) -> project cur d) (Seq.uncons (window (state cur) { cur with query = { cur.query with limit = 1 } }))
let find_one t ?selector ?sort ?skip ?fields () = first (find t ?selector ?sort ?skip ?fields ())

let distinct t ~key ?selector () =
  let cur = find t ?selector () in
  Distinct.values (Path.parse key) (Seq.map snd (selected cur))

(* ---- writing ------------------------------------------------------------------------ *)

let set_validator t v =
  let compiled = Option.map (fun v -> (v, Matcher.compile v)) v in
  changing t (fun s -> { s with validator = compiled })

let valid s doc = match s.validator with None -> true | Some (_, m) -> Matcher.matches m doc
let id_of doc = Option.value ~default:Bson.Null (Bson.get doc "_id")
let event op place ?new_doc ?old_doc doc = { op; id = Diff.id_to_string (id_of doc); place; new_doc; old_doc }

let with_id t doc =
  match Bson.get doc "_id" with
  | Some id -> Id.check id; Id.first doc
  | None -> Bson.Document (("_id", String (t.gen_id ())) :: Bson.fields doc)

let move s at ?before ?after () = Option.map (fun (i : Indexes.t) -> i.move ~at ~before ~after) s.indexes
let replacing s at before after = { s with docs = Docs.add at after s.docs; indexes = move s at ~before ~after () }

let placing s key at doc =
  { s with docs = Docs.add at doc s.docs; ids = Entries.add key at s.ids; next = at + 1; indexes = move s at ~after:doc () }

let adding s doc =
  Limits.check doc;
  if not (valid s doc) then Refused.invalid doc;
  let id = id_of doc in
  let key = Key_codec.encode id in
  if Entries.find key s.ids <> None then Refused.duplicate ~index:"_id_" [ id ];
  placing s key s.next doc

let insert t doc =
  commit t (fun s ->
      let doc = Calendar.stamp (with_id t doc) in
      (adding s doc, [ event Insert s.next ~new_doc:doc doc ], Diff.id_to_string (id_of doc)))

let put t doc =
  commit t (fun s ->
      let doc = with_id t doc in
      match place_of s (id_of doc) with
      | None -> (adding s doc, [ event Insert s.next ~new_doc:doc doc ], ())
      | Some at ->
        let old = Docs.find at s.docs in
        if Bson.same old doc then (s, [], ())
        else (replacing s at old doc, [ event Update at ~new_doc:doc ~old_doc:old doc ], ()))

(* the documents a query finds, changed: each as it was, if it was there, and as it is *)
let rewrite t ?insert (q : Observer.query) change =
  commit t (fun s ->
      match (List.of_seq (placed s q), insert) with
      | [], Some insert ->
        let doc = with_id t (insert ()) in
        (adding s doc, [ event Insert s.next ~new_doc:doc doc ], [ (None, doc) ])
      | found, _ ->
        let one (s, events, changed) (at, old) =
          let doc = change old in
          let changed = (Some old, doc) :: changed in
          if doc == old then (s, events, changed)
          else begin
            Limits.check doc;
            (* what was not valid before may stay so *)
            if valid s old && not (valid s doc) then Refused.invalid doc;
            (replacing s at old doc, event Update at ~new_doc:doc ~old_doc:old doc :: events, changed)
          end
        in
        let s, events, changed = List.fold_left one (s, [], []) found in
        (s, List.rev events, List.rev changed))

let modify t ?(upsert = false) ?filters query change =
  let change = Modifier.compile ?filters change in
  let q = Observer.query query in
  if upsert then Modifier.check_upsert q.selector;
  let position = if Modifier.positional change then Matcher.position q.selector else fun _ -> None in
  let insert = if upsert then Some (fun () -> Modifier.insert change q.selector) else None in
  rewrite t ?insert q (fun old -> Modifier.apply ?position:(position old) change old)

let one_or_all ~multi selector = Backend.query ~selector ~limit:(if multi then 0 else 1) ()
let update t ?(multi = false) ?upsert ?filters selector change = List.length (modify t ?upsert ?filters (one_or_all ~multi selector) change)

let removing (s, events) (at, old) =
  ( { s with docs = Docs.remove at s.docs; ids = Entries.remove (Key_codec.encode (id_of old)) at s.ids; indexes = move s at ~before:old () },
    event Remove at ~old_doc:old old :: events )

let take t query =
  let q = Observer.query query in
  commit t (fun s ->
      let found = List.of_seq (placed s q) in
      let s, events = List.fold_left removing (s, []) found in
      (s, List.rev events, List.map snd found))

let remove t selector = List.length (take t (Backend.query ~selector ()))

let remove_id t id =
  let object_id = match Codec.object_id_bytes id with _ -> [ Bson.Object_id id ] | exception Invalid_argument _ -> [] in
  commit t (fun s ->
      match List.find_map (place_of s) (Bson.String id :: object_id) with
      | None -> (s, [], false)
      | Some at ->
        let s, events = removing (s, []) (at, Docs.find at s.docs) in
        (s, events, true))

(* ---- going back ---------------------------------------------------------------------- *)

let tx_snapshot t = Atomic.get t.state

let tx_restore t before =
  commit t (fun now ->
      let undo at is was =
        match (is, was) with
        | Some d, None -> Some (event Remove at ~old_doc:d d)
        | None, Some d -> Some (event Insert at ~new_doc:d d)
        | Some d, Some e when d != e -> Some (event Update at ~new_doc:e ~old_doc:d e)
        | _ -> None
      in
      ({ before with version = now.version }, List.map snd (Docs.bindings (Docs.merge undo now.docs before.docs)), ()))

(* ---- drafts --------------------------------------------------------------------------- *)

(* [log] is what was written into it, the last first *)
type draft = { original : t; view : t; since : snapshot; log : change list ref }

let draft original =
  let since = Atomic.get original.state and log = ref [] in
  let view = holding since original.gen_id in
  ignore (Fanout.subscribe view.fan ~ready:true (fun (_, change) -> log := change :: !log));
  { original; view; since; log }

let view d = d.view

exception Conflict

let same_rules a b = a.validator == b.validator && List.equal ( == ) (specs a) (specs b)

(* One change once more, where others may have written meanwhile. [places] has the new ones of documents that are new. *)
let again (s, places, events) change =
  let at = Option.value ~default:change.place (Docs.find_opt change.place places) in
  let is_there old = match Docs.find_opt at s.docs with Some doc -> doc == old | None -> false in
  match (change.old_doc, change.new_doc) with
  | None, Some doc when place_of s (id_of doc) = None ->
    (placing s (Key_codec.encode (id_of doc)) s.next doc, Docs.add change.place s.next places, { change with place = s.next } :: events)
  | Some old, Some doc when is_there old -> (replacing s at old doc, places, { change with place = at } :: events)
  | Some old, None when is_there old -> (fst (removing (s, []) (at, old)), places, { change with place = at } :: events)
  | _ -> raise Conflict

(* what a draft makes of the collection as it is now, and the changes in their order *)
let onto now d =
  let mine = Atomic.get d.view.state and log = List.rev !(d.log) in
  if now == d.since then (mine, log)
  else if not (same_rules now d.since && same_rules mine d.since) then raise Conflict
  else
    let s, _, events = List.fold_left again (now, Docs.empty, []) log in
    (s, List.rev events)

let publish drafts =
  let written = List.filter (fun d -> Atomic.get d.view.state != d.since) drafts in
  let rec all = function
    | [] -> ()
    | d :: rest ->
      Mutex.protect d.original.writing (fun () ->
          let state, events = onto (Atomic.get d.original.state) d in
          all rest;
          become d.original state events)
  in
  (* one order for all, so that two who publish do not wait for each other *)
  match all (List.sort (fun a b -> Int.compare a.original.number b.original.number) written) with
  | () -> List.iter (fun d -> Fanout.pump d.original.fan) written; true
  | exception (Conflict | Refused.Refused _) -> false

let overwrite d =
  let one = function
    | { new_doc = Some doc; _ } -> put d.original doc
    | { old_doc = Some old; _ } -> ignore (remove d.original (Bson.Document [ ("_id", id_of old) ]))
    | _ -> ()
  in
  List.iter one (List.rev !(d.log))

(* ---- observing ------------------------------------------------------------------------ *)

type handle = { stop : unit -> unit }

let watch t f =
  let sub = Fanout.subscribe t.fan ~ready:true (fun (_, change) -> f change) in
  { stop = (fun () -> Fanout.unsubscribe t.fan sub) }

let on_drained t k = Fanout.on_drained t.fan k

(* The observer is registered together with the state it starts from. What changes while it is told of that state waits for
   it, and what that state already had is not told again. *)
let observing cur ~start route =
  let since = ref max_int in
  let sub, initial =
    Mutex.protect cur.coll.writing (fun () ->
        since := (state cur).version;
        (Fanout.subscribe cur.coll.fan ~ready:false (fun (version, change) -> if version > !since then route change), state cur))
  in
  start (List.of_seq (window initial cur));
  Fanout.ready cur.coll.fan sub;
  { stop = (fun () -> Fanout.unsubscribe cur.coll.fan sub) }

let observe_changes cur ?(added = fun _ _ -> ()) ?(changed = fun _ _ _ -> ()) ?(removed = fun _ -> ()) () =
  let now () = List.of_seq (window (state cur) cur) in
  let observer = Observer.create cur.query ~window:now ~added ~changed ~removed in
  observing cur ~start:(Observer.start observer) (fun ch -> Observer.change observer ~before:ch.old_doc ~after:ch.new_doc)

let observe cur ?(added = fun _ -> ()) ?(changed = fun _ _ -> ()) ?(removed = fun _ -> ()) () =
  let shown = ref [] in
  let show docs =
    let docs = List.map (fun d -> (Diff.doc_id d, d)) docs in
    let table l =
      let t = Hashtbl.create 64 in
      List.iter (fun (id, d) -> Hashtbl.replace t id d) l;
      t
    in
    let was = table !shown and now = table docs in
    List.iter (fun (id, d) -> if not (Hashtbl.mem now id) then removed d) !shown;
    List.iter
      (fun (id, d) ->
        match Hashtbl.find_opt was id with None -> added d | Some old -> if not (old == d || Bson.same old d) then changed d old)
      docs;
    shown := docs
  in
  observing cur ~start:show (fun _ -> show (List.of_seq (window (state cur) cur)))

(* ---- pipelines ----------------------------------------------------------------------------- *)

let aggregate ?others t stages =
  let pipeline = Aggregate.compile ~indexes:(indexes t) stages in
  let first, rest = Aggregate.split pipeline in
  let read =
    Option.map (fun other name selector () -> (let c = other name in window (Atomic.get c.state) (find c ~selector ())) ()) others
  in
  let cur = find t ~selector:first.selector ~sort:first.sort ~skip:first.skip ?limit:first.limit () in
  let docs = Aggregate.run ?read rest (window (state cur) cur) in
  match Aggregate.output pipeline with
  | None -> docs
  | Some o ->
    let target =
      match others with
      | Some other when o.db = None -> other o.into
      | _ -> Refused.refuse 40601 "there is no collection %S to write to here" o.into
    in
    let ops target =
      { Output.indexes = indexes target;
        insert = (fun d -> ignore (insert target d));
        update = (fun selector change -> rewrite target (Observer.query (one_or_all ~multi:false selector)) change <> []);
        clear = (fun () -> ignore (remove target (Document []))) }
    in
    let rec write () =
      let d = draft target in
      Output.write o (ops d.view) docs;
      if not (publish [ d ]) then write ()
    in
    write ();
    []
