open Query
module Docs = Map.Make (Int)
module By_value = Map.Make (Bson)
module Places = Set.Make (Int)

type doc = Bson.t
type change_op = Insert | Update | Remove
type change = { op : change_op; id : string; place : int; new_doc : doc option; old_doc : doc option }

(* the key is an array of one value per field, which sorts right behind its beginnings *)
type index = { spec : Key.spec; entries : Places.t By_value.t }

(* Everything a collection holds, as one value that never changes: a reader takes it and needs no lock, and a transaction
   keeps the old one. A document's number is its place in the order of insertion. *)
type snapshot = {
  docs : doc Docs.t;
  ids : int By_value.t;
  next : int;
  version : int;
  indexes : (string * index) list;
  validator : (Bson.t * Matcher.t) option;
}

type t = { number : int; writing : Mutex.t; state : snapshot Atomic.t; fan : (int * change) Fanout.t; gen_id : unit -> string }

let empty = { docs = Docs.empty; ids = By_value.empty; next = 0; version = 0; indexes = []; validator = None }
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

let forget at doc (name, index) =
  let without entries key =
    By_value.update (Bson.Array key)
      (function Some set -> ( match Places.remove at set with s when Places.is_empty s -> None | s -> Some s) | None -> None)
      entries
  in
  (name, { index with entries = List.fold_left without index.entries (Key.of_document index.spec doc) })

let remember ~check at doc (name, index) =
  let with_ entries key =
    let add = function
      | None -> Some (Places.singleton at)
      | Some set ->
        if check && index.spec.unique && not (Places.is_empty (Places.remove at set)) then Refused.duplicate ~index:name key;
        Some (Places.add at set)
    in
    By_value.update (Bson.Array key) add entries
  in
  (name, { index with entries = List.fold_left with_ index.entries (Key.of_document index.spec doc) })

let ensure_index ?partial ?expire_after t ~name ~keys ~unique ~sparse =
  let spec = Key.spec ~name ~unique ~sparse ?partial ?expire_after keys in
  changing t (fun s ->
      if Key.known spec (List.map (fun (_, i) -> i.spec) s.indexes) then s
      else { s with indexes = Docs.fold (remember ~check:true) s.docs (name, { spec; entries = By_value.empty }) :: s.indexes })

let drop_index t ~name = changing t (fun s -> { s with indexes = List.remove_assoc name s.indexes })
let index_names t = List.map fst (Atomic.get t.state).indexes
let indexes t = List.map (fun (_, i) -> i.spec) (Atomic.get t.state).indexes

(* ---- reading --------------------------------------------------------------------- *)

let of_value index v =
  By_value.to_seq_from (Bson.Array [ v ]) index.entries
  |> Seq.take_while (function Bson.Array (w :: _), _ -> Bson.equal v w | _ -> false)
  |> Seq.fold_left (fun all (_, set) -> Places.union all set) Places.empty

(* the places where a selector can match, if an index or the _id says so *)
let candidates s selector =
  let rec look = function
    | Matcher.Field ("_id", Eq v) -> Some (match By_value.find_opt v s.ids with Some at -> Places.singleton at | None -> Places.empty)
    | Field ("_id", In (vs, [])) -> Some (Array.fold_left (fun all v -> match By_value.find_opt v s.ids with Some at -> Places.add at all | None -> all) Places.empty vs)
    | Field (name, Eq v) -> by_index name [| v |]
    | Field (name, In (vs, [])) -> by_index name vs
    | And l -> List.find_map look l
    | _ -> None
  and by_index name vs =
    (* an index knows the elements of an array and not the array, and a sparse one does not know what is missing *)
    let usable (_, i) =
      match i.spec.fields with
      | field :: _ when (i.spec.kind = Ordered || i.spec.kind = Hashed) && i.spec.partial = None ->
        field.name = name && Array.for_all (function Bson.Array _ -> false | Null -> not i.spec.sparse | _ -> true) vs
      | _ -> false
    in
    Option.map
      (fun (_, i) -> Array.fold_left (fun all v -> Places.union all (of_value i v)) Places.empty vs)
      (List.find_opt usable s.indexes)
  in
  look (Matcher.node selector)

let matching ?(backwards = false) s selector =
  let docs =
    match candidates s selector with
    | Some places ->
      Seq.filter_map (fun at -> Option.map (fun d -> (at, d)) (Docs.find_opt at s.docs)) (if backwards then Places.to_rev_seq places else Places.to_seq places)
    | None -> if backwards then Docs.to_rev_seq s.docs else Docs.to_seq s.docs
  in
  if Matcher.is_all selector then docs else Seq.filter (fun (_, d) -> Matcher.matches selector d) docs

type cursor = { coll : t; query : Observer.query }

let of_query coll q = { coll; query = Observer.query q }
let find t ?selector ?sort ?skip ?limit ?fields () = of_query t (Backend.query ?selector ?sort ?skip ?limit ?fields ())

(* what a query finds, each document with its place *)
let placed s (q : Observer.query) =
  let found = matching ~backwards:(Sorter.backwards q.order) s q.selector in
  let found =
    match Matcher.nearest q.selector with
    | Some distance when Sorter.fields q.order = [] ->
      List.of_seq found |> List.map (fun (at, d) -> (distance d, (at, d))) |> List.stable_sort (fun (a, _) (b, _) -> Float.compare a b)
      |> List.to_seq |> Seq.map snd
    | _ when Sorter.fields q.order = [] -> found
    | _ -> List.to_seq (Sorter.sort_by ?limit:(if q.limit = 0 then None else Some (q.skip + q.limit)) q.order snd found)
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
let count cur = if Matcher.is_all cur.query.selector then Docs.cardinal (state cur).docs else Seq.length (selected cur)
let is_empty cur = Seq.is_empty (selected cur)
let for_each cur f = List.iter f (fetch cur)
let map cur f = List.map f (fetch cur)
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

let store s at doc = { s with docs = Docs.add at doc s.docs; indexes = List.map (remember ~check:true at doc) s.indexes }

let replacing s at old doc = store { s with indexes = List.map (forget at old) s.indexes } at doc
let placing s at doc = store { s with ids = By_value.add (id_of doc) at s.ids; next = max s.next (at + 1) } at doc

let adding s doc =
  Limits.check doc;
  if not (valid s doc) then Refused.invalid doc;
  let id = id_of doc in
  if By_value.mem id s.ids then Refused.duplicate ~index:"_id_" [ id ];
  placing s s.next doc

let insert t doc =
  commit t (fun s ->
      let doc = Calendar.stamp (with_id t doc) in
      (adding s doc, [ event Insert s.next ~new_doc:doc doc ], Diff.id_to_string (id_of doc)))

let put t doc =
  commit t (fun s ->
      let doc = with_id t doc in
      match By_value.find_opt (id_of doc) s.ids with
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
  ( { s with docs = Docs.remove at s.docs; ids = By_value.remove (id_of old) s.ids; indexes = List.map (forget at old) s.indexes },
    event Remove at ~old_doc:old old :: events )

let take t query =
  let q = Observer.query query in
  commit t (fun s ->
      let found = List.of_seq (placed s q) in
      let s, events = List.fold_left removing (s, []) found in
      (s, List.rev events, List.map snd found))

let remove t selector = List.length (take t (Backend.query ~selector ()))

let remove_id t id =
  commit t (fun s ->
      let known = List.find_map (fun id -> By_value.find_opt id s.ids) [ Bson.String id; Object_id id ] in
      match known with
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

(* [changes] has each document that is not as it was, by its place: what it was, and what it is. *)
type draft = { original : t; view : t; since : snapshot; changes : (doc option * doc option) Docs.t ref }

let draft original =
  let since = Atomic.get original.state in
  let view = holding since original.gen_id and changes = ref Docs.empty in
  let note (_, c) = changes := Docs.update c.place (fun known -> Some (Option.fold ~none:c.old_doc ~some:fst known, c.new_doc)) !changes in
  ignore (Fanout.subscribe view.fan ~ready:true note);
  { original; view; since; changes }

let view d = d.view

exception Conflict

let same_rules a b = a.validator == b.validator && List.equal (fun (_, i) (_, j) -> i.spec == j.spec) a.indexes b.indexes

(* What a draft makes of the collection as it is now. All that it changes is taken out before anything is put in, for two
   documents can have swapped a key. *)
let onto now d =
  let mine = Atomic.get d.view.state and changes = !(d.changes) in
  let told at = function
    | None, Some doc -> Some (event Insert at ~new_doc:doc doc)
    | Some old, None -> Some (event Remove at ~old_doc:old old)
    | Some old, Some doc when doc != old -> Some (event Update at ~new_doc:doc ~old_doc:old doc)
    | _ -> None
  in
  let take_out at (was, _) s =
    match (was, Docs.find_opt at s.docs) with
    | None, _ -> s
    | Some old, Some doc when doc == old -> fst (removing (s, []) (at, old))
    | _ -> raise Conflict
  in
  let put_in at (was, is) (s, events) =
    let at = if was = None then s.next else at in
    let s = match is with None -> s | Some doc when By_value.mem (id_of doc) s.ids -> raise Conflict | Some doc -> placing s at doc in
    (s, Option.to_list (told at (was, is)) @ events)
  in
  if now == d.since then (mine, List.filter_map (fun (at, change) -> told at change) (Docs.bindings changes))
  else if not (same_rules now d.since && same_rules mine d.since) then raise Conflict
  else
    let s, events = Docs.fold put_in changes (Docs.fold take_out changes now, []) in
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
    | _, Some doc -> put d.original doc
    | Some old, None -> ignore (remove d.original (Bson.Document [ ("_id", id_of old) ]))
    | None, None -> ()
  in
  Docs.iter (fun _ change -> one change) !(d.changes)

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
  let indexes = List.map (fun (_, i) -> i.spec) (Atomic.get t.state).indexes in
  let pipeline = Aggregate.compile ~indexes stages in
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
      { Output.indexes = List.map (fun (_, i) -> i.spec) (Atomic.get target.state).indexes;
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
