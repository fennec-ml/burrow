open Query

type t = { catalog : Catalog.t; log : Oplog.t }
type work = [ `W ] Catalog.work
type updated = { matched : int; modified : int; upserted : Bson.t option }

let id_of doc = Option.value ~default:Bson.Null (Bson.get doc "_id")
let valid (c : Catalog.collection) doc = match c.validator with None -> true | Some (_, m) -> Matcher.matches m doc
let changed (w : work) c ?before ?after () = w.changes <- (c, { Catalog.before; after }) :: w.changes

(* MongoDB's limit, which its drivers rely on *)
let largest = 16 * 1024 * 1024

let encode doc =
  let s = Codec.encode doc in
  if String.length s > largest then Refused.refuse 10334 "BSONObj size: %d is invalid. Size must be between 0 and 16793600(16MB)" (String.length s);
  s

(* ---- index entries -------------------------------------------------------------------------------- *)

let note t (w : work) c index (e : Index.entries) = Catalog.note w t.catalog c index ~multikey:e.opened ~cut:e.cut

let duplicate (w : work) (spec : Key.spec) key =
  w.clash <- Some (spec, key);
  Refused.duplicate ~index:spec.name key

let check_unique (w : work) (index : Catalog.index) ~id doc keys =
  if index.spec.unique then
    List.iter
      (fun key ->
        let same = Store.scan w.txn index.table { lo = key; hi = Index.successor key } in
        if Seq.exists (fun (_, other) -> not (String.equal other id)) same then
          duplicate w index.spec (List.find (fun values -> String.equal (Index.key index.spec values) key) (Key.of_document index.spec doc)))
      keys

let enter (w : work) (index : Catalog.index) ~id key = Store.put w.txn index.table (key ^ id) id
let leave (w : work) (index : Catalog.index) ~id key = ignore (Store.del w.txn index.table (key ^ id))

(* both sorted *)
let rec minus a b =
  match (a, b) with
  | [], _ -> []
  | l, [] -> l
  | x :: a', y :: b' -> ( match String.compare x y with 0 -> minus a' b' | c when c < 0 -> x :: minus a' b | _ -> minus a b')

(* what each index loses and gains, checked before anything is written *)
let moves w (c : Catalog.collection) ~check ~id ?before ?after () =
  let keys index = function Some doc -> (Index.entries index doc : Index.entries) | None -> { keys = []; opened = false; cut = false } in
  List.filter_map
    (fun (index : Catalog.index) ->
      match (before, after) with
      | Some a, Some b when Index.untouched index a b -> None
      | _ ->
        let old = keys index before and now = keys index after in
        let gained = minus now.keys old.keys in
        if check then Option.iter (fun doc -> check_unique w index ~id doc gained) after;
        Some (index, now, minus old.keys now.keys, gained))
    c.indexes

let move t w c ~id moves =
  List.iter
    (fun (index, now, lost, gained) ->
      note t w c index now;
      List.iter (leave w index ~id) lost;
      List.iter (enter w index ~id) gained)
    moves

(* ---- single documents ---------------------------------------------------------------------------------- *)

let new_id () = Bson.Object_id (Id.object_id ())

let with_id make_id doc =
  match Bson.get doc "_id" with
  | Some id -> (id, doc)
  | None ->
    let id = make_id () in
    (id, Bson.Document (("_id", id) :: Bson.fields doc))

let ids = Key.spec ~unique:true ~name:"_id_" (Bson.doc [ ("_id", Bson.Int 1) ])

let insert t (w : work) c ?(make_id = new_id) doc =
  let id, doc = with_id make_id doc in
  let key = Index.id id in
  if not (valid c doc) then Refused.invalid doc;
  let encoded = encode doc in
  let moves = moves w c ~check:true ~id:key ~after:doc () in
  let records = Catalog.create t.catalog w c in
  if not (Store.add w.txn records key encoded) then duplicate w ids [ id ];
  if Index.id_is_cut key then Catalog.note_long_ids t.catalog w c;
  move t w c ~id:key moves;
  Oplog.append t.log w.txn Insert ~ns:c.name ~id (Some encoded);
  changed w c ~after:doc ();
  id

let replace t (w : work) c ~before doc =
  let id = id_of before in
  let key = Index.id id in
  (* what was not valid before may stay so *)
  if c.Catalog.validator <> None && valid c before && not (valid c doc) then Refused.invalid doc;
  let encoded = encode doc in
  let moves = moves w c ~check:true ~id:key ~before ~after:doc () in
  Store.put w.txn (Catalog.create t.catalog w c) key encoded;
  move t w c ~id:key moves;
  Oplog.append t.log w.txn Update ~ns:c.name ~id (Some encoded);
  changed w c ~before ~after:doc ()

let delete t (w : work) c doc =
  let id = id_of doc in
  let key = Index.id id in
  Option.iter (fun records -> ignore (Store.del w.txn records key)) (Catalog.table w c);
  move t w c ~id:key (moves w c ~check:false ~id:key ~before:doc ());
  Oplog.append t.log w.txn Delete ~ns:c.name ~id None;
  changed w c ~before:doc ()

(* ---- by selector ------------------------------------------------------------------------------------------ *)

let nothing = Bson.Document []

let query ?(sort = nothing) ~multi selector : Observer.query =
  { selector; order = Sorter.compile sort; skip = 0; limit = (if multi then 0 else 1); projection = Projection.none }

(* read to the end before the first of them is written *)
let targets w c q = List.map Reader.document (List.of_seq (Reader.find w c q))

let modify t w c selector change before =
  let position = if Modifier.positional change then Matcher.position selector before else None in
  let after = Modifier.apply ?position change before in
  if after != before then replace t w c ~before after;
  after

let upsert t w c ?(make_id = new_id) selector change =
  let doc = snd (with_id make_id (Modifier.insert change selector)) in
  let id = insert t w c doc in
  (doc, { matched = 0; modified = 0; upserted = Some id })

let update t w c ~multi ~upsert:wanted ?sort ?filters ?vars ?make_id selector change =
  let selector = Matcher.compile ?vars selector and change = Modifier.compile ?filters ?vars change in
  match targets w c (query ?sort ~multi selector) with
  | [] when wanted -> snd (upsert t w c ?make_id selector change)
  | found ->
    let one n before = Catalog.keep_pace w; if modify t w c selector change before == before then n else n + 1 in
    let modified = List.fold_left one 0 found in
    { matched = List.length found; modified; upserted = None }

let remove t w c ~multi ?vars selector =
  let found = targets w c (query ~multi (Matcher.compile ?vars selector)) in
  List.iter (fun doc -> Catalog.keep_pace w; delete t w c doc) found;
  List.length found

let find_and_modify t w c (q : Observer.query) ~upsert:wanted ?filters ?vars ?make_id what =
  let found = match targets w c { q with limit = 1 } with [] -> None | d :: _ -> Some d in
  match (what, found) with
  | `Remove, None -> (None, None, { matched = 0; modified = 0; upserted = None })
  | `Remove, Some d -> delete t w c d; (Some d, None, { matched = 1; modified = 1; upserted = None })
  | `Update change, _ -> (
    let change = Modifier.compile ?filters ?vars change in
    match found with
    | Some before ->
      let after = modify t w c q.selector change before in
      (Some before, Some after, { matched = 1; modified = (if after == before then 0 else 1); upserted = None })
    | None when wanted -> let doc, updated = upsert t w c ?make_id q.selector change in (None, Some doc, updated)
    | None -> (None, None, { matched = 0; modified = 0; upserted = None }))

let output t w (o : Output.t) docs =
  if o.db <> None then Refused.refuse 40601 "a pipeline can only write into its own database here";
  let c = Catalog.collection t.catalog o.into in
  let q selector = query ~multi:false (Matcher.compile selector) in
  let unique names =
    let same (i : Catalog.index) =
      Catalog.usable w i && i.spec.unique && i.spec.partial = None
      && List.sort compare (List.map (fun (f : Key.field) -> f.name) i.spec.fields) = List.sort compare names
    in
    List.exists same c.indexes
  in
  let find selector = match targets w c (q selector) with d :: _ -> Some d | [] -> None in
  let into : Output.target =
    { find;
      insert = (fun d -> ignore (insert t w c d));
      replace = (fun selector d -> Option.iter (fun before -> replace t w c ~before (Modifier.apply (Modifier.compile d) before)) (find selector));
      clear = (fun () -> ignore (remove t w c ~multi:true nothing));
      unique }
  in
  Output.write o into docs

(* ---- replay and filling --------------------------------------------------------------------------------------- *)

let replay t (w : work) (e : Oplog.entry) =
  let c = Catalog.collection t.catalog e.ns in
  let key = Index.id e.id in
  let before = Reader.get w c e.id in
  (match e.doc with
   | Some doc ->
     let moves = moves w c ~check:false ~id:key ?before ~after:doc () in
     Store.put w.txn (Catalog.create t.catalog w c) key (Codec.encode doc);
     if Index.id_is_cut key then Catalog.note_long_ids t.catalog w c;
     move t w c ~id:key moves
   | None ->
     Option.iter (fun records -> ignore (Store.del w.txn records key)) (Catalog.table w c);
     move t w c ~id:key (moves w c ~check:false ~id:key ?before ()));
  if before <> None || e.doc <> None then changed w c ?before ?after:e.doc ();
  Oplog.record t.log w.txn e

let fill t (w : work) c (index : Catalog.index) ~from ~most =
  match Catalog.table w c with
  | None -> None
  | Some records ->
    let n = ref 0 and last = ref from in
    Seq.iter
      (fun (id, data) ->
        let doc = Codec.decode data in
        let e = Index.entries index doc in
        check_unique w index ~id doc e.keys;
        note t w c index e;
        List.iter (enter w index ~id) e.keys;
        incr n;
        last := id)
      (Seq.take most (Store.scan w.txn records { lo = from; hi = None }));
    if !n < most then None else Some (!last ^ "\000")
