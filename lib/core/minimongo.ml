open Query

type doc = Bson.t
type change_op = Insert | Update | Remove
type change = { op : change_op; id : string; place : int; new_doc : doc option; old_doc : doc option }

(* Everything a collection holds, as one value that never changes: a reader takes it and needs no lock, and a transaction
   keeps the old one. *)
type snapshot = {
  docs : Docs.t;
  ids : Entries.t;
  version : int;
  indexes : Indexes.t option;
  validator : (Bson.t * Matcher.t) option;
}

type t = { writing : Mutex.t; state : snapshot Atomic.t; fan : (int * change) Fanout.t; gen_id : unit -> string }

let empty = { docs = Docs.empty; ids = Entries.empty; version = 0; indexes = None; validator = None }

let create ?(gen_id = fun () -> Id.random_id ()) () =
  { writing = Mutex.create (); state = Atomic.make empty; fan = Fanout.create (); gen_id }

(* The events go into the queue together with the new state, and out to the observers after the lock. *)
let commit t f =
  let result =
    Mutex.protect t.writing (fun () ->
        let state, events, result = f (Atomic.get t.state) in
        let version = state.version + 1 in
        Atomic.set t.state { state with version };
        List.iter (fun e -> Fanout.enqueue t.fan (version, e)) events;
        result)
  in
  Fanout.pump t.fan;
  result

let changing t f = commit t (fun s -> (f s, [], ()))

(* ---- indexes ------------------------------------------------------------------ *)

let specs s = Option.fold ~none:[] ~some:Indexes.specs s.indexes

let ensure_index ?partial ?expire_after t ~name ~keys ~unique ~sparse =
  let spec = Key.spec ~name ~unique ~sparse ?partial ?expire_after keys in
  changing t (fun s -> if Key.known spec (specs s) then s else { s with indexes = Some (Indexes.add s.indexes spec (Docs.to_seq (Fun.const true) s.docs)) })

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
  let backwards = Sorter.backwards order and node = Matcher.node selector in
  let of_places places : Indexes.found =
    { docs = List.to_seq (List.map (fun at -> (at, Docs.find s.docs at)) places);
      sorted = false;
      exact = (match node with Field _ -> true | _ -> false);
      count = (fun () -> List.length places);
      stages = (fun () -> Bson.doc [ ("stage", Bson.str "IDHACK") ]) }
  in
  let of_index () = Option.bind s.indexes (fun (i : Indexes.t) -> i.find ~ids:s.ids ~docs:s.docs selector order ~wanted) in
  match if backwards then None else match by_id s node with Some places -> Some (of_places places) | None -> of_index () with
  | Some found -> found
  | None ->
    let docs = Docs.to_seq ~backwards (Matcher.matches selector) s.docs in
    let direction = if backwards then "backward" else "forward" in
    { docs;
      sorted = false;
      exact = true;
      count = (fun () -> if Matcher.is_all selector then Entries.size s.ids else Seq.length docs);
      stages = (fun () -> Bson.doc [ ("stage", Bson.str "COLLSCAN"); ("direction", Bson.str direction) ]) }

(* those that match, after the first [skip] of them and no more than [limit] *)
let rec part keep ~skip ~limit docs () =
  if limit = 0 then Seq.Nil
  else
    match docs () with
    | Seq.Nil -> Seq.Nil
    | Cons ((_, doc), rest) when not (keep doc) -> part keep ~skip ~limit rest ()
    | Cons (_, rest) when skip > 0 -> part keep ~skip:(skip - 1) ~limit rest ()
    | Cons (found, rest) -> Seq.Cons (found, part keep ~skip ~limit:(limit - 1) rest)

let matching selector (found : Indexes.found) ~skip ~limit =
  if found.exact && skip = 0 && limit = max_int then found.docs
  else part (if found.exact then Fun.const true else Matcher.matches selector) found.docs ~skip ~limit

type cursor = { coll : t; query : Observer.query }

let of_query coll q = { coll; query = Observer.query q }
let find t ?selector ?sort ?skip ?limit ?fields () = of_query t (Backend.query ?selector ?sort ?skip ?limit ?fields ())

(* what a query finds, each document with its place *)
let placed s (q : Observer.query) =
  let wanted = Observer.wanted q in
  let found = look s q.selector q.order ~wanted in
  let all () = matching q.selector found ~skip:0 ~limit:max_int in
  let part_of docs = part (Fun.const true) ~skip:q.skip ~limit:(wanted - q.skip) (List.to_seq docs) in
  match Matcher.nearest q.selector with
  | Some distance when Sorter.fields q.order = [] ->
    List.of_seq (Seq.map (fun ((_, d) as placed) -> (distance d, placed)) (all ()))
    |> List.stable_sort (fun (a, _) (b, _) -> Float.compare a b) |> List.map snd |> part_of
  | _ when found.sorted || Sorter.fields q.order = [] -> matching q.selector found ~skip:q.skip ~limit:(wanted - q.skip)
  | _ -> part_of (Sorter.sort_by ~limit:wanted q.order snd (all ()))

let window s cur = Seq.map snd (placed s cur.query)
let listed s cur = List.map snd (List.of_seq (placed s cur.query))
let query cur = cur.query
let project cur doc = Observer.project cur.query doc
let state cur = Atomic.get cur.coll.state
let rows cur = List.of_seq (placed (state cur) cur.query)
let fetch cur = List.map (project cur) (listed (state cur) cur)

(* all that match the selector, whatever the rest of the query says *)
let selected cur = placed (state cur) { cur.query with order = Sorter.none; skip = 0; limit = 0 }

let count cur =
  let found = look (state cur) cur.query.selector Sorter.none ~wanted:max_int in
  if found.exact then found.count () else Seq.length (selected cur)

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
let inserted s doc = event Insert (Docs.next s.docs) ~new_doc:doc doc

let with_id t doc =
  match Bson.get doc "_id" with
  | Some id -> Id.check id; Id.first doc
  | None -> Bson.Document (("_id", String (t.gen_id ())) :: Bson.fields doc)

let move s at ?before ?after () = Option.map (fun (i : Indexes.t) -> i.move ~at ~before ~after) s.indexes
let replacing s at before after = { s with docs = Docs.replace at after s.docs; indexes = move s at ~before ~after () }

let adding s doc =
  let id = id_of doc and at = Docs.next s.docs in
  let key = Key_codec.encode id in
  if Entries.find key s.ids <> None then Refused.duplicate ~index:"_id_" [ id ];
  if not (valid s doc) then Refused.invalid doc;
  { s with docs = Docs.add doc s.docs; ids = Entries.add key at s.ids; indexes = move s at ~after:doc () }

let insert t doc =
  commit t (fun s ->
      let doc = Calendar.stamp (with_id t doc) in
      (adding s doc, [ inserted s doc ], Diff.id_to_string (id_of doc)))

let put t doc =
  commit t (fun s ->
      let doc = with_id t doc in
      match place_of s (id_of doc) with
      | None -> (adding s doc, [ inserted s doc ], ())
      | Some at ->
        let old = Docs.find s.docs at in
        if Bson.same old doc then (s, [], ())
        else (replacing s at old doc, [ event Update at ~new_doc:doc ~old_doc:old doc ], ()))

(* the documents a query finds, changed: each as it was, if it was there, and as it is *)
let rewrite t ~upsert (q : Observer.query) change =
  let positional = Modifier.positional change in
  commit t (fun s ->
      match List.of_seq (placed s q) with
      | [] when upsert ->
        let doc = with_id t (Modifier.insert change q.selector) in
        (adding s doc, [ inserted s doc ], [ (None, doc) ])
      | found ->
        let one (s, events, changed) (at, old) =
          let doc = Modifier.apply ?position:(if positional then Matcher.position q.selector old else None) change old in
          let changed = (Some old, doc) :: changed in
          if doc == old then (s, events, changed)
          else begin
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
  rewrite t ~upsert q change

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
        let s, events = removing (s, []) (at, Docs.find s.docs at) in
        (s, events, true))

(* ---- transactions -------------------------------------------------------------------- *)

let tx_snapshot t = Atomic.get t.state

let tx_restore t before =
  commit t (fun now ->
      let undo (at, (is, was)) =
        if was == Bson.Null then event Remove at ~old_doc:is is
        else if is == Bson.Null then event Insert at ~new_doc:was was
        else event Update at ~new_doc:was ~old_doc:is was
      in
      ({ before with version = now.version }, List.map undo (Docs.changes now.docs before.docs), ()))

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
  start (listed initial cur);
  Fanout.ready cur.coll.fan sub;
  { stop = (fun () -> Fanout.unsubscribe cur.coll.fan sub) }

let observe_changes cur ?(added = fun _ _ -> ()) ?(changed = fun _ _ _ -> ()) ?(removed = fun _ -> ()) () =
  let now () = listed (state cur) cur in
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
  observing cur ~start:show (fun _ -> show (listed (state cur) cur))

(* ---- pipelines ----------------------------------------------------------------------------- *)

let aggregate ?others t stages =
  let stages, output = Output.split stages in
  let head = Aggregate.split stages in
  let read =
    Option.map (fun other name selector () -> (let c = other name in window (Atomic.get c.state) (find c ~selector ())) ()) others
  in
  let rest = Aggregate.compile ?read head.rest in
  let cur = find t ~selector:head.selector ~sort:head.sort ~skip:head.skip ?limit:head.limit () in
  let docs = List.of_seq (Aggregate.run rest (window (state cur) cur)) in
  match output with
  | None -> docs
  | Some o ->
    let target =
      match others with
      | Some other when o.db = None -> other o.into
      | _ -> Refused.refuse 40601 "there is no collection %S to write to here" o.into
    in
    let before = tx_snapshot target in
    let ops =
      { Output.indexes = indexes target;
        insert = (fun d -> ignore (insert target d));
        update = (fun selector change -> rewrite target ~upsert:false (Observer.query (one_or_all ~multi:false selector)) change <> []);
        clear = (fun () -> ignore (remove target (Document []))) }
    in
    (try Output.write o ops docs with e -> tx_restore target before; raise e);
    []
