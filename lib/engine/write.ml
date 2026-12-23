open Query

type t = { catalog : Catalog.t; log : Oplog.t }
type work = [ `W ] Catalog.work
type updated = { matched : int; modified : int; upserted : Bson.t option }

let id_of doc = Option.value ~default:Bson.Null (Bson.get doc "_id")
let validate (w : work) (c : Catalog.collection) ?before doc =
  match c.validation with
  | Some v when not (w.unchecked || Validation.takes v ?before doc) -> w.invalid <- Some doc; Refused.invalid doc
  | _ -> ()

let changed (w : work) c ?before ?after () = w.changes <- (c, { Catalog.before; after }) :: w.changes

let command t (w : work) name what v = Oplog.append t.log w.txn Command ~ns:name ~id:Bson.Null (Document (Codec.encode (Bson.doc [ (what, v) ])))

let records t w (c : Catalog.collection) =
  if not c.listed && Catalog.table w c = None then command t w c.name "create" Null;
  Catalog.create t.catalog w c

(* MongoDB's limits, which its drivers rely on *)
let largest = 16 * 1024 * 1024
let deepest = 180

let encode doc =
  let s = Codec.encode ~deepest doc in
  if String.length s > largest then Refused.refuse 10334 "BSONObj size: %d is invalid. Size must be between 0 and 16793600(16MB)" (String.length s);
  s

(* ---- index entries -------------------------------------------------------------------------------- *)

let note t (w : work) c index (e : Index.entries) = Catalog.note w t.catalog c index ~multikey:e.opened ~cut:e.cut

let duplicate (w : work) (spec : Key.spec) key =
  w.clash <- Some (spec, key);
  Refused.duplicate ~index:spec.name key

let check_unique (w : work) (index : Catalog.index) ~id doc keys =
  if Place.unique index.spec then
    List.iter
      (fun key ->
        let same = Store.entries_of w.txn index.table { lo = key; hi = Index.successor key } in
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
  | Some id -> (id, Id.first doc)
  | None ->
    let id = make_id () in
    (id, Bson.Document (("_id", id) :: Bson.fields doc))

(* a document that is there: the key it lies under, and its bytes *)
type found = { key : string; doc : Bson.t; size : int }

let found (raw : Raw.t) = { key = Raw.key raw; doc = Raw.decode raw; size = raw.size }

let replace t (w : work) c ~before:({ key; doc = before; size } : found) ?delta doc =
  validate w c ~before doc;
  let encoded = encode doc in
  let moves = moves w c ~check:true ~id:key ~before ~after:doc () in
  Store.put w.txn (records t w c) key encoded;
  move t w c ~id:key moves;
  Capped.grown t.catalog w c (String.length encoded - size);
  Oplog.append t.log w.txn Update ~ns:c.name ~id:(id_of before) (match delta with Some delta -> Changed delta | None -> Document encoded);
  changed w c ~before ~after:doc ()

let delete t (w : work) c { key; doc; size } =
  Option.iter (fun records -> ignore (Store.del w.txn records key)) (Catalog.table w c);
  move t w c ~id:key (moves w c ~check:false ~id:key ~before:doc ());
  Capped.grown t.catalog w c (-size);
  Oplog.append t.log w.txn Delete ~ns:c.name ~id:(id_of doc) Nothing;
  changed w c ~before:doc ()

let rec make_room t w c = match Capped.too_much t.catalog w c with Some oldest -> delete t w c (found oldest); make_room t w c | None -> ()

let add t (w : work) c ?(make_id = new_id) doc =
  let id, doc = with_id make_id doc in
  let key = Place.next t.catalog w c id in
  validate w c doc;
  let encoded = encode doc in
  let moves = moves w c ~check:true ~id:key ~after:doc () in
  let records = records t w c in
  if not (Store.add w.txn records key encoded) then duplicate w Place.ids [ id ];
  if Index.id_is_cut key then Catalog.note_long_ids t.catalog w c;
  move t w c ~id:key moves;
  Capped.entered t.catalog w c (String.length encoded);
  Oplog.append t.log w.txn Insert ~ns:c.name ~id (Document encoded);
  changed w c ~after:doc ();
  make_room t w c;
  id

let insert t w c ?make_id doc = add t w c ?make_id (Calendar.stamp doc)

(* ---- by selector ------------------------------------------------------------------------------------------ *)

let nothing = Bson.Document []

let query ?(sort = nothing) ~multi selector : Observer.query =
  { selector; order = Sorter.compile sort; skip = 0; limit = (if multi then 0 else 1); projection = Projection.none }

(* read to the end before the first of them is written *)
let targets w c q = Reader.find w c q ~give:found

let modify t w c selector change (before : found) =
  let position = if Modifier.positional change then Matcher.position selector before.doc else None in
  let after = Modifier.apply ?position change before.doc in
  let delta () = if Oplog.kept t.log then Modifier.delta ?position change ~before:before.doc ~after else None in
  if after != before.doc then replace t w c ~before ?delta:(delta ()) after;
  after

let upsert t w c ?make_id selector change =
  let doc = Modifier.insert change selector in
  let id = add t w c ?make_id doc in
  (Bson.Document (("_id", id) :: List.remove_assoc "_id" (Bson.fields doc)), { matched = 0; modified = 0; upserted = Some id })

let update t w c ~multi ~upsert:wanted ?sort ?filters ?vars ?make_id selector change =
  let change = Modifier.compile ?vars ?filters change in
  let selector = Matcher.compile ?vars selector in
  if wanted then Modifier.check_upsert selector;
  match targets w c (query ?sort ~multi selector) with
  | [] when wanted -> snd (upsert t w c ?make_id selector change)
  | found ->
    let one n (before : found) = Catalog.keep_pace w; if modify t w c selector change before == before.doc then n else n + 1 in
    let modified = List.fold_left one 0 found in
    { matched = List.length found; modified; upserted = None }

let remove t w c ~multi ?vars selector =
  let found = targets w c (query ~multi (Matcher.compile ?vars selector)) in
  List.iter (fun it -> Catalog.keep_pace w; delete t w c it) found;
  List.length found

let find_and_modify t w c (q : Observer.query) ~upsert:wanted ?filters ?vars ?make_id what =
  let found = match targets w c { q with limit = 1 } with [] -> None | d :: _ -> Some d in
  match (what, found) with
  | `Remove, None -> (None, None, { matched = 0; modified = 0; upserted = None })
  | `Remove, Some it -> delete t w c it; (Some it.doc, None, { matched = 1; modified = 1; upserted = None })
  | `Update change, _ -> (
    let change = Modifier.compile ?vars ?filters change in
    if wanted then Modifier.check_upsert q.selector;
    match found with
    | Some before ->
      let after = modify t w c q.selector change before in
      (Some before.doc, Some after, { matched = 1; modified = (if after == before.doc then 0 else 1); upserted = None })
    | None when wanted -> let doc, updated = upsert t w c ?make_id q.selector change in (None, Some doc, updated)
    | None -> (None, None, { matched = 0; modified = 0; upserted = None }))

let output t w (o : Output.t) docs =
  if o.db <> None then Refused.refuse 40601 "a pipeline can only write into its own database here";
  let c = Catalog.collection t.catalog o.into in
  let update selector change =
    match targets w c (query ~multi:false (Matcher.compile selector)) with
    | before :: _ -> let after = change before.doc in if after != before.doc then replace t w c ~before after; true
    | [] -> false
  in
  let clear () =
    (match Catalog.kind w c with
     | Capped _ -> Refused.refuse 17152 "namespace '%s' is capped so it can't be used for $out" c.name
     | Ordinary | View _ | Clustered _ | Series _ -> ());
    ignore (remove t w c ~multi:true nothing)
  in
  let into : Output.target =
    { indexes = List.filter_map (fun (i : Catalog.index) -> if Catalog.usable w i then Some i.spec else None) c.indexes;
      insert = (fun d -> ignore (insert t w c d));
      update;
      clear }
  in
  Output.write o into docs

(* ---- replay and filling --------------------------------------------------------------------------------------- *)

(* As it was written elsewhere. A document has the same place there and here only where they lie by their ids. *)
let replay t (w : work) (e : Oplog.entry) =
  let c = Catalog.collection t.catalog e.ns in
  let before = Reader.get w c e.id ~give:found in
  let after =
    match (e.what, before) with
    | Nothing, _ -> None
    | Document doc, _ -> Some (Codec.decode doc)
    | Changed delta, Some it -> Some (Delta.apply delta it.doc)
    | Changed _, None -> Refused.refuse 47 "the log changes a document that is not here: %s in %s" (Bson.to_string e.id) e.ns
  in
  let key = match before with Some it -> it.key | None -> Place.next t.catalog w c e.id in
  let old = Option.map (fun it -> it.doc) before and size = Option.fold ~none:0 ~some:(fun it -> it.size) before in
  let moves = moves w c ~check:false ~id:key ?before:old ?after () in
  (match after with
   | Some doc ->
     let encoded = Codec.encode doc in
     Store.put w.txn (Catalog.create t.catalog w c) key encoded;
     if Index.id_is_cut key then Catalog.note_long_ids t.catalog w c;
     if before = None then Capped.entered t.catalog w c (String.length encoded) else Capped.grown t.catalog w c (String.length encoded - size)
   | None ->
     Option.iter (fun records -> ignore (Store.del w.txn records key)) (Catalog.table w c);
     Capped.grown t.catalog w c (-size));
  move t w c ~id:key moves;
  if before <> None || after <> None then changed w c ?before:old ?after ();
  Oplog.record t.log w.txn e

let fill t (w : work) c (index : Catalog.index) ~from ~most =
  match Catalog.table w c with
  | None -> None
  | Some records ->
    let n = ref 0 and last = ref from in
    Seq.iter
      (fun (id, data) ->
        Catalog.keep_pace w;
        let doc = Codec.decode data in
        let e = Index.entries index doc in
        check_unique w index ~id doc e.keys;
        note t w c index e;
        List.iter (enter w index ~id) e.keys;
        incr n;
        last := id)
      (Store.entries_of w.txn records ~most { lo = from; hi = None });
    if !n < most then None else Some (!last ^ "\000")
