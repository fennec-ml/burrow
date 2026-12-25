open Query

type doc = Bson.t
type change_op = Insert | Update | Remove
type change = { op : change_op; id : string; place : int; new_doc : doc option; old_doc : doc option }

(* Everything a collection holds, as one value that never changes: a reader takes it and needs no lock, and a transaction
   keeps the old one. *)
type snapshot = {
  collation : Collation.t option;
  docs : Docs.t;
  ids : Entries.t;
  version : int;
  indexes : Indexes.t option;
  validator : (Bson.t * Matcher.t) option;
}

type t = { number : int; writing : Mutex.t; state : snapshot Atomic.t; live : Live.t; gen_id : unit -> string }

let empty = { collation = None; docs = Docs.empty; ids = Entries.empty; version = 0; indexes = None; validator = None }
let made = Atomic.make 0
let holding state gen_id = { number = Atomic.fetch_and_add made 1; writing = Mutex.create (); state = Atomic.make state; live = Live.create (); gen_id }
let plain ?(gen_id = fun () -> Id.random_id ()) () = holding empty gen_id
let create ?gen_id () = Modifier.whole (); plain ?gen_id ()

(* What is written goes into the queue together with the new state, and out to the observers after the lock. *)
let become t state writes =
  let version = state.version + 1 in
  Atomic.set t.state { state with version };
  if writes <> [] && Live.is_observed t.live then Fanout.enqueue (Live.fan t.live) (Written (version, writes))

let commit t f =
  let result =
    Mutex.protect t.writing (fun () ->
        let state, writes, result = f (Atomic.get t.state) in
        become t state writes;
        result)
  in
  Fanout.pump (Live.fan t.live);
  result

let changing t f = commit t (fun s -> (f s, [], ()))

type handle = { stop : unit -> unit }

let listen t f =
  let fan = Live.fan t.live in
  let sub = Fanout.subscribe fan (function Live.Written (_, writes) -> List.iter f writes | Again _ -> ()) in
  { stop = (fun () -> Fanout.unsubscribe fan sub) }

(* ---- indexes ------------------------------------------------------------------ *)

let specs s = Option.fold ~none:[] ~some:Indexes.specs s.indexes

let ensure_index ?partial ?expire_after ?options ?collation ?name ?(unique = false) ?(sparse = false) t ~keys =
  let name = match name with Some name -> name | None -> Key.usual_name keys in
  let said = Vars.collated collation Vars.none in
  changing t (fun s ->
      let { Vars.collation; _ } = Vars.within s.collation said in
      let spec = Key.spec ~name ~unique ~sparse ?partial ?expire_after ?options ?collation keys in
      if Key.known spec (specs s) then s
      else begin
        Key.check_build spec;
        Key.check_number ~of_:"a collection in memory" ~before:(1 + List.length (specs s)) [ spec ];
        { s with indexes = Some (Indexes.add s.indexes spec (Docs.to_seq (Fun.const true) s.docs)) }
      end)

let drop_index t ~name = changing t (fun s -> { s with indexes = Option.bind s.indexes (fun i -> Indexes.drop i name) })
let indexes t = specs (Atomic.get t.state)
let index_names t = List.map (fun (i : Key.spec) -> i.name) (indexes t)

(* ---- reading --------------------------------------------------------------------- *)

let key_of s id = Key_codec.encode (Collation.entry s.collation id)
let place_of s id = Entries.find (key_of s id) s.ids

(* where the documents of these ids are, if a selector says so *)
let rec by_id s (node : Selector.node) =
  let place id = Entries.find (Key_codec.encode id) s.ids in
  match node with
  | Field ("_id", c) -> (
    match Selector.values ?collation:s.collation c with
    | Some [ id ] -> Some (Option.to_list (place id))
    | ids -> Option.map (fun ids -> List.sort_uniq Int.compare (List.filter_map place ids)) ids)
  | And l -> List.find_map (by_id s) l
  | Doc { known = Some node; _ } -> by_id s node
  | _ -> None

let look ?(reading = true) ?scored s selector order ~wanted : Indexes.found =
  let backwards = Sorter.backwards order and node = Matcher.node selector in
  let of_places places : Indexes.found =
    { docs = List.to_seq (List.map (fun at -> (at, Docs.find s.docs at)) places);
      sorted = false;
      exact = (match node with Field _ -> true | _ -> false);
      count = (fun () -> List.length places);
      stages = (fun () -> Bson.doc [ ("stage", Bson.str "IDHACK") ]) }
  in
  let of_index () =
    Option.bind s.indexes (fun (i : Indexes.t) -> i.find ~collation:s.collation ~ids:s.ids ~docs:s.docs ?scored selector order ~reading ~wanted)
  in
  let is_text = Matcher.has_text selector in
  if is_text && s.indexes = None then Refused.refuse 27 "text index required for $text query";
  match if backwards then None else match if is_text then None else by_id s node with Some places -> Some (of_places places) | None -> of_index () with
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

type cursor = { coll : t; asked : Backend.query; query : Observer.query }

let prepared s asked = Observer.plain ?collation:s.collation asked
let of_query coll asked = { coll; asked; query = prepared (Atomic.get coll.state) asked }
let find t ?selector ?sort ?skip ?limit ?fields ?collation () = of_query t (Backend.query ?selector ?sort ?skip ?limit ?fields ?collation ())

let from_near_to_far s ~limit (near : Matcher.near) =
  let nearest = Best.make limit (fun (a, _) (b, _) -> Float.compare a b) and distance = Matcher.distance near in
  let add ((_, doc) as placed) = let d = distance doc in if Geo.is_in_range near.centre d then Best.add nearest (d, placed) in
  Seq.iter add (matching near.others (look s near.others Sorter.none ~wanted:max_int) ~skip:0 ~limit:max_int);
  List.map snd (Best.list nearest)

(* what a query finds, each document with its place *)
let placed s (q : Observer.query) =
  let wanted = Observer.wanted q in
  let part_of docs = part (Fun.const true) ~skip:q.skip ~limit:(wanted - q.skip) (List.to_seq docs) in
  let told docs = Scored.all_told q.tell docs in
  match Matcher.near q.selector with
  | Some near when Sorter.fields q.order = [] -> told (part_of (from_near_to_far s near ~limit:wanted))
  | _ ->
    let found = look s ~scored:q.scored q.selector q.order ~wanted in
    if found.sorted || Sorter.fields q.order = [] then told (matching q.selector found ~skip:q.skip ~limit:(wanted - q.skip))
    else part_of (Sorter.sort_by ~limit:wanted q.order snd (told (matching q.selector found ~skip:0 ~limit:max_int)))

let window s cur = Seq.map snd (placed s cur.query)
let listed s cur = List.map snd (List.of_seq (placed s cur.query))
let query cur = cur.query
let project cur doc = Observer.project cur.query doc
let state cur = Atomic.get cur.coll.state
let rows cur = List.of_seq (placed (state cur) { cur.query with scored = false })
let fetch cur = List.map (project cur) (listed (state cur) cur)

(* all that match the selector, whatever the rest of the query says *)
let selected cur = placed (state cur) { cur.query with order = Sorter.none; skip = 0; limit = 0 }

let counted s selector =
  let found = look s selector Sorter.none ~reading:false ~wanted:max_int in
  if found.exact then found.count () else Seq.length (matching selector found ~skip:0 ~limit:max_int)

let count cur = counted (state cur) cur.query.selector

let is_empty cur = Seq.is_empty (placed (state cur) { cur.query with order = Sorter.none; skip = 0; limit = 1 })
let for_each cur f = List.iter f (fetch cur)
let map cur f = List.map f (fetch cur)
let explain cur = (look (state cur) cur.query.selector cur.query.order ~wanted:(Observer.wanted cur.query)).stages ()
let first cur = Option.map (fun (d, _) -> project cur d) (Seq.uncons (window (state cur) { cur with query = { cur.query with limit = 1 } }))
let find_one t ?selector ?sort ?skip ?fields ?collation () = first (find t ?selector ?sort ?skip ?fields ?collation ())

let distinct t ~key ?selector ?collation () =
  let cur = find t ?selector ?collation () in
  Distinct.values ?collation:cur.query.collation (Distinct.path key) (Seq.map snd (selected cur))

(* ---- writing ------------------------------------------------------------------------ *)

let ensure_collation t spec =
  let collation = Collation.of_collection spec in
  let is_new s = s.version = 0 in
  changing t (fun s ->
      if is_new s || Collation.same s.collation collation then { s with collation }
      else Refused.refuse 48 "the collection is there already, but with another collation than %s" (Bson.to_string spec))

let set_validator t v =
  changing t (fun s -> { s with validator = Option.map (fun v -> (v, Matcher.compile ~vars:{ Vars.none with collation = s.collation } v)) v })

let valid s doc = match s.validator with None -> true | Some (_, m) -> Matcher.matches m doc
let validate s doc = match s.validator with Some (rule, _) when not (valid s doc) -> Invalid.refuse ?collation:s.collation ~rule doc | _ -> ()

let id_of doc = Option.value ~default:Bson.Null (Bson.get doc "_id")

let inserted place doc = Live.written ~place ~after:doc ()
let updated place old doc = Live.written ~place ~before:old ~after:doc ()
let removed place old = Live.written ~place ~before:old ()

let with_id t doc =
  let id, doc = Id.given doc ~make:(fun () -> Bson.String (t.gen_id ())) in
  Id.check id;
  doc

let move s at ?before ?after () = Option.map (fun (i : Indexes.t) -> i.move ~at ~before ~after) s.indexes
let replacing s at before after = { s with docs = Docs.replace at after s.docs; indexes = move s at ~before ~after () }

let placing s doc =
  let id = id_of doc and at = Docs.next s.docs in
  match Entries.add ~alone:true (key_of s id) at s.ids with
  | ids -> { s with docs = Docs.add doc s.docs; ids; indexes = move s at ~after:doc () }
  | exception Entries.Taken -> Key.duplicate Key.id [ id ]

let adding way s doc =
  Limits.check way doc;
  validate s doc;
  placing s doc

let insert t doc =
  commit t (fun s ->
      let doc = Calendar.stamp (with_id t doc) in
      (adding Insert s doc, [ inserted (Docs.next s.docs) doc ], Diff.id_to_string (id_of doc)))

let put t doc =
  commit t (fun s ->
      let doc = with_id t doc in
      match place_of s (id_of doc) with
      | None -> (adding Insert s doc, [ inserted (Docs.next s.docs) doc ], ())
      | Some at ->
        let old = Docs.find s.docs at in
        if Bson.same old doc then (s, [], ())
        else (replacing s at old doc, [ updated at old doc ], ()))

(* the documents a query finds, changed: each as it was, if it was there, and as it is *)
let rewrite t ?insert (q : Observer.query) change =
  commit t (fun s ->
      match (List.of_seq (placed s q), insert) with
      | [], Some insert ->
        let doc = with_id t (insert ()) in
        (adding Upsert s doc, [ inserted (Docs.next s.docs) doc ], [ (None, doc) ])
      | found, _ ->
        let one (s, events, changed) (at, found) =
          let old = Scored.bare found in
          let doc = change old in
          let changed = (Some found, Scored.carry found doc) :: changed in
          if doc == old then (s, events, changed)
          else begin
            Limits.check Update doc;
            (* what was not valid before may stay so *)
            if valid s old then validate s doc;
            (replacing s at old doc, updated at old doc :: events, changed)
          end
        in
        let s, events, changed = List.fold_left one (s, [], []) found in
        (s, List.rev events, List.rev changed))

let modify t ?(upsert = false) ?filters query change =
  let q = prepared (Atomic.get t.state) query in
  let change = Modifier.plain ~vars:{ (Vars.scripted Vars.none) with collation = q.collation } ?filters change in
  if upsert then Modifier.check_upsert q.selector;
  if q.limit <> 1 then Modifier.check_many change;
  let position = if Modifier.positional change then Matcher.position q.selector else fun _ -> None in
  let insert = if upsert then Some (fun () -> Modifier.insert change q.selector) else None in
  rewrite t ?insert q (fun old -> Modifier.apply ?position:(position old) change old)

let update t ?(multi = false) ?upsert ?filters ?collation selector change =
  List.length (modify t ?upsert ?filters (Backend.query ~selector ~limit:(if multi then 0 else 1) ?collation ()) change)

let removing (s, events) (at, old) =
  let old = Scored.bare old in
  ( { s with docs = Docs.remove at s.docs; ids = Entries.remove (key_of s (id_of old)) at s.ids; indexes = move s at ~before:old () },
    removed at old :: events )

let take t query =
  let q = prepared (Atomic.get t.state) query in
  commit t (fun s ->
      let found = List.of_seq (placed s q) in
      let s, events = List.fold_left removing (s, []) found in
      (s, List.rev events, List.map snd found))

let remove ?collation t selector = List.length (take t (Backend.query ~selector ?collation ()))

let remove_id t id =
  let object_id = match Codec.object_id_bytes id with _ -> [ Bson.Object_id id ] | exception Invalid_argument _ -> [] in
  commit t (fun s ->
      match List.find_map (place_of s) (Bson.String id :: object_id) with
      | None -> (s, [], false)
      | Some at ->
        let s, events = removing (s, []) (at, Docs.find s.docs at) in
        (s, events, true))

(* ---- going back ---------------------------------------------------------------------- *)

let tx_snapshot t = Atomic.get t.state

let tx_restore t before =
  commit t (fun now ->
      let undo (at, (is, was)) =
        if was == Bson.Null then removed at is else if is == Bson.Null then inserted at was else updated at is was
      in
      (* one that was removed and put again has two places, and is gone from one before it is back at the other *)
      let new_ones, others = List.partition (fun (_, (_, was)) -> was == Bson.Null) (Docs.changes now.docs before.docs) in
      ({ before with version = now.version }, List.map undo (new_ones @ others), ()))

(* ---- drafts --------------------------------------------------------------------------- *)

(* [log] is what was written into it, the last first *)
type draft = { original : t; view : t; since : snapshot; log : Live.written list ref }

let draft original =
  let since = Atomic.get original.state and log = ref [] in
  let view = holding since original.gen_id in
  ignore (listen view (fun written -> log := written :: !log));
  { original; view; since; log }

let view d = d.view

exception Conflict

module Places = Map.Make (Int)

let same_rules a b = a.collation == b.collation && a.validator == b.validator && List.equal ( == ) (specs a) (specs b)

(* One change once more, where others may have written meanwhile. [places] has the new ones of documents that are new. *)
let again (s, places, events) (w : Live.written) =
  let at = Option.value ~default:w.place (Places.find_opt w.place places) in
  let is_there old = Docs.find s.docs at == old in
  match (w.before, w.after) with
  | None, Some doc ->
    let place = Docs.next s.docs in
    (placing s doc, Places.add w.place place places, { w with place } :: events)
  | Some old, Some doc when is_there old -> (replacing s at old doc, places, { w with place = at } :: events)
  | Some old, None when is_there old -> (fst (removing (s, []) (at, old)), places, { w with place = at } :: events)
  | _ -> raise Conflict

(* what a draft makes of the collection as it is now, and the changes in their order *)
let onto now d =
  let mine = Atomic.get d.view.state and log = List.rev !(d.log) in
  if now == d.since then (mine, log)
  else if not (same_rules now d.since && same_rules mine d.since) then raise Conflict
  else
    let s, _, events = List.fold_left again (now, Places.empty, []) log in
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
  | () -> List.iter (fun d -> Fanout.pump (Live.fan d.original.live)) written; true
  | exception (Conflict | Refused.Refused _) -> false

let overwrite d =
  let one (w : Live.written) = match w.after with Some doc -> put d.original doc | None -> ignore (remove d.original (Bson.Document [ ("_id", w.id) ])) in
  List.iter one (List.rev !(d.log))

(* ---- observing ------------------------------------------------------------------------ *)

let watch t f =
  let op before after = match (before, after) with None, _ -> Insert | Some _, Some _ -> Update | Some _, None -> Remove in
  listen t (fun { id; place; before; after; _ } ->
      f { op = op before after; id = Diff.id_to_string id; place; new_doc = after; old_doc = before })

let on_drained t k = Fanout.on_drained (Live.fan t.live) k

let follow cur ?settled ?alone tell =
  let read asked =
    let q = prepared (state cur) asked in
    fun () -> let s = state cur in (s.version, placed s q)
  in
  let text () = Option.bind (state cur).indexes Indexes.text in
  { stop = Live.observe cur.coll.live ~text ?settled ?alone ~read (Observer.said (state cur).collation cur.asked) tell }

let observe_changes cur ?(added = fun _ _ -> ()) ?(changed = fun _ _ _ -> ()) ?(removed = fun _ -> ()) () =
  follow cur (Observer.by_fields ~added ~changed ~removed)

let observe cur ?(added = fun _ -> ()) ?(changed = fun _ _ -> ()) ?(removed = fun _ -> ()) () =
  follow cur (Observer.by_document ~added ~changed ~removed)

let observe_count t ?collation selector tell =
  let counter = Observer.counter ?collation selector tell in
  let cur = of_query t counter.asked in
  let alone () = let s = state cur in counter.begin_with (counted s cur.query.selector); (s.version, Seq.empty) in
  follow cur ~settled:counter.settled ~alone counter.move

(* ---- pipelines ----------------------------------------------------------------------------- *)

(* The collation is one for all that a pipeline reads, whatever the default of another collection is. *)
let aggregate ?others ?collation t stages =
  let vars = { (Vars.within (Atomic.get t.state).collation (Vars.scripted (Vars.make ?collation []))) with said = true } in
  (* no other one has such a name *)
  let itself = "\000" in
  let pipeline = Aggregate.compile ~vars ~indexes:(indexes t) ~from:itself stages in
  let over host ?conditions ?into ~vars coll pipeline =
    let first, rest = Aggregate.split ~host ?conditions pipeline and s = Atomic.get coll.state in
    let query = Backend.query ~selector:first.selector ~sort:first.sort ~skip:first.skip ?limit:first.limit () in
    let query = { (Observer.query ~vars ?collation:s.collation query) with scored = Aggregate.scored rest } in
    Aggregate.run ~host ?into rest (Seq.map snd (placed s query))
  in
  let named name = if name = itself then Some t else Option.map (fun other -> other name) others in
  let rec host : Aggregate.host =
    { run =
        (fun ~vars name ->
          match named name with
          | Some coll -> fun ?asked conditions stages out -> ignore (over host ~conditions ~into:out ~vars coll (Aggregate.part ?asked ~vars stages))
          | None -> Aggregate.nobody.run ~vars name);
      by_value = Aggregate.nobody.by_value;
      indexes = (fun name -> Option.fold ~none:[] ~some:(fun coll -> Key.id_in (Atomic.get coll.state).collation :: indexes coll) (named name));
      view = Fun.const [];
      pace = None }
  in
  let docs = lazy (over host ~vars t pipeline) in
  match Aggregate.output pipeline with
  | None -> Lazy.force docs
  | Some o ->
    let target =
      match others with
      | Some other when o.db = None -> other o.into
      | _ -> Refused.refuse 40601 "there is no collection %S to write to here" o.into
    in
    let insert_all target = List.iter (fun d -> ignore (insert target d)) in
    let update target selector change =
      let change = Option.fold ~none:Fun.id ~some:(fun change before -> Modifier.apply (Lazy.force change) before) change in
      rewrite target { (Observer.plain (Backend.query ~limit:1 ())) with selector } change <> []
    in
    let write_into target =
      match o.how with
      | Anew (Some _) -> Refused.refuse 72 "there are no time series here"
      | Anew None -> let docs = Lazy.force docs in ignore (remove target (Document [])); insert_all target docs
      | Merged merging ->
        let collation = (Atomic.get target.state).collation in
        let into = Output.merge_into { collation; indexes = indexes target; insert = (fun d -> insert_all target [ d ]); update = update target } merging in
        Output.write into (Lazy.force docs)
    in
    let rec write () =
      let d = draft target in
      write_into d.view;
      if not (publish [ d ]) then write ()
    in
    write ();
    []
