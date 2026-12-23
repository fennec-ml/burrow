open Query

type t = { catalog : Catalog.t; log : Oplog.t }
type work = [ `W ] Catalog.work
type updated = { matched : int; modified : int; upserted : Bson.t option }

let id_of doc = Option.value ~default:Bson.Null (Bson.get doc "_id")
let is_date = function Some (Bson.Date _) -> true | _ -> false

let validate (w : work) (c : Catalog.collection) ?before doc =
  (match Catalog.kind w c with
   | Series { time; _ } when not (is_date (Bson.get doc time)) -> Refused.refuse 2 "'%s' must be present and contain a valid BSON UTC datetime value" time
   | _ -> ());
  match c.validation with
  | None -> ()
  | Some _ when w.unchecked -> ()
  | Some v when w.misfit = None && Validation.takes_all v -> ()
  | Some v -> (
    match Validation.judge v ?before doc with
    | Fits -> ()
    | Taken -> if Validation.is_told v then Option.iter (fun tell -> tell doc) w.misfit
    | Not_taken -> w.invalid <- Some doc; Refused.invalid doc)

(* Of views and time series change streams tell little, and nothing by their UUID. *)
let uuid w (c : Catalog.collection) = match Catalog.kind w c with View _ | Series _ -> "" | Ordinary | Capped _ | Clustered _ -> c.uuid

(* what has no _id cannot be told of *)
let is_logged t c = Oplog.kept t.log && Place.has_ids c

let log t (w : work) (c : Catalog.collection) ~id ?was what =
  if is_logged t c then
    let before = match was with Some doc when c.images -> Some (Codec.encode doc) | _ -> None in
    w.log <- Oplog.append t.log w.txn w.log ~ns:c.name ~uuid:(uuid w c) ~id ?before what

let command t w c what =
  log t w c ~id:Bson.Null (Command (Bson.doc what));
  Catalog.is_about w c

let command_for_all t (w : work) what =
  if Oplog.kept t.log then w.log <- Oplog.append t.log w.txn w.log ~ns:"" ~uuid:"" ~id:Bson.Null (Command (Bson.doc what))

let records t w (c : Catalog.collection) =
  if not (Catalog.is_there w c) then command t w c [ ("create", Document []) ];
  Catalog.create t.catalog w c

(* ---- index entries -------------------------------------------------------------------------------- *)

let note t (w : work) c index (e : Index.entries) = Catalog.note w t.catalog c index ~arrays:e.arrays ~cut:e.cut

let duplicate (w : work) (spec : Key.spec) key =
  w.clash <- Some (spec, key);
  Refused.duplicate ~index:spec.name key

let check_unique (w : work) (index : Catalog.index) ~id doc =
  List.iter (fun key ->
      let same = Store.entries_of w.txn index.table (Plan.point key) in
      if Seq.exists (fun (_, other) -> not (String.equal other id)) same then
        duplicate w index.spec (Key.values index.spec doc ~of_key:(fun k -> String.equal (Index.shorten k) key)))

let enter (w : work) (index : Catalog.index) ~id key = Store.put w.txn index.table (key ^ id) id
let leave (w : work) (index : Catalog.index) ~id key = ignore (Store.del w.txn index.table (key ^ id))

let tell (w : work) (index : Catalog.index) text ~id document = w.texts <- Text_writer.add w.texts w.txn index.table text ~id document

(* What an index loses and gains, and what it has to know of the texts of the document. *)
type move = {
  index : Catalog.index;
  now : Index.entries;
  lost : string list;
  gained : string list;
  texts : (Text_index.t * Text_index.document option) option;
}

(* all of that, checked before anything is written *)
let moves w (c : Catalog.collection) ~check ~id ?before ?after () =
  let keys (index : Catalog.index) = function Some doc -> Index.entries index.spec doc | None -> { keys = []; arrays = []; cut = false } in
  List.filter_map
    (fun (index : Catalog.index) ->
      match (before, after) with
      | Some a, Some b when Key.untouched index.spec a b -> None
      | _ ->
        let old = keys index before and now = keys index after in
        let gained = Key.minus now.keys old.keys in
        if check && Key.guards index.spec then Option.iter (fun doc -> check_unique w index ~id doc gained) after;
        let texts text = Option.map (fun document -> (text, document)) (Key.text_change index.spec text ~id ?before ?after ()) in
        Some { index; now; lost = Key.minus old.keys now.keys; gained; texts = Option.bind index.spec.text texts })
    c.indexes

let move t w c ~id moves =
  List.iter
    (fun { index; now; lost; gained; texts } ->
      Option.iter (fun filling -> Filling.leave_out filling id) index.building;
      note t w c index now;
      List.iter (leave w index ~id) lost;
      List.iter (enter w index ~id) gained;
      Option.iter (fun (text, document) -> tell w index text ~id document) texts)
    moves;
  let all of_ = List.fold_left (fun n move -> n + List.length (of_ move)) 0 moves in
  Option.iter (fun effort -> Effort.write effort ~entered:(all (fun move -> move.gained)) ~left:(all (fun move -> move.lost))) w.effort

(* ---- single documents ---------------------------------------------------------------------------------- *)

let new_id () = Bson.Object_id (Id.object_id ())

let with_id make_id doc =
  match Bson.get doc "_id" with
  | Some id -> (id, Id.first doc)
  | None ->
    let id = make_id () in
    (id, Bson.Document (("_id", id) :: Bson.fields doc))

(* a document that is there: the key it lies under, its bytes, and how well it answers a [$text] if somebody asks for that *)
type found = { key : string; doc : Bson.t; size : int; score : float option }

let found ?score (raw : Raw.t) = { key = Raw.key raw; doc = Raw.decode raw; size = raw.size; score }
let with_score it doc = Option.fold ~none:doc ~some:(fun score -> Scored.put score doc) it.score

let replace t (w : work) c ~before:({ key; doc = before; size; _ } : found) ?delta doc =
  let encoded = Limits.encode Update doc in
  validate w c ~before doc;
  let moves = moves w c ~check:true ~id:key ~before ~after:doc () in
  Store.put w.txn (records t w c) key encoded;
  move t w c ~id:key moves;
  Capped.grown t.catalog w c (String.length encoded - size);
  log t w c ~id:(id_of before) ~was:before (match delta with Some delta -> Changed delta | None -> Replaced encoded);
  Catalog.changed w c ~before ~after:doc ()

let delete t (w : work) c { key; doc; size; _ } =
  Option.iter (fun records -> ignore (Store.del w.txn records key)) (Catalog.table w c);
  move t w c ~id:key (moves w c ~check:false ~id:key ~before:doc ());
  Capped.grown t.catalog w c (-size);
  log t w c ~id:(id_of doc) ~was:doc Deleted;
  Catalog.changed w c ~before:doc ()

let rec make_room t w c = match Capped.too_much t.catalog w c with Some oldest -> delete t w c (found oldest); make_room t w c | None -> ()

let add t (w : work) c way ?(make_id = new_id) doc =
  let id, doc = if Place.has_ids c then with_id make_id doc else (Bson.Null, doc) in
  let key = Place.next t.catalog w c id in
  let encoded = Limits.encode way doc in
  validate w c doc;
  let there () = Option.is_some (Reader.get w c id ~give:ignore) in
  let moves = try moves w c ~check:true ~id:key ~after:doc () with Refused.Refused (11000, _) when there () -> duplicate w Key.id [ id ] in
  let records = records t w c in
  if not (Store.add w.txn records key encoded) then duplicate w Key.id [ id ];
  if Index.id_is_cut key then Catalog.note_long_ids t.catalog w c;
  move t w c ~id:key moves;
  Capped.entered t.catalog w c (String.length encoded);
  log t w c ~id (Inserted encoded);
  Catalog.changed w c ~after:doc ();
  make_room t w c;
  id

let insert t w c ?make_id doc = add t w c Insert ?make_id (if w.Catalog.verbatim then doc else Calendar.stamp doc)

(* ---- by selector ------------------------------------------------------------------------------------------ *)

let nothing = Bson.Document []

let query ?(sort = nothing) ~multi selector =
  let scored = Option.is_some (Matcher.text selector) in
  { (Observer.matching ~limit:(if multi then 0 else 1) selector) with order = Sorter.compile ~scored sort; scored = scored && Scored.is_asked sort }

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
  let id = add t w c Upsert ?make_id doc in
  (Bson.Document (("_id", id) :: List.remove_assoc "_id" (Bson.fields doc)), { matched = 0; modified = 0; upserted = Some id })

let update t w c ~multi ~upsert:wanted ?sort ?filters ?vars ?make_id selector change =
  let change = Modifier.compile ?vars ?filters ~verbatim:w.Catalog.verbatim change in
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
  | `Remove, Some it -> delete t w c it; (Some (with_score it it.doc), None, { matched = 1; modified = 1; upserted = None })
  | `Update change, _ -> (
    let change = Modifier.compile ?vars ?filters ~verbatim:w.Catalog.verbatim change in
    if wanted then Modifier.check_upsert q.selector;
    match found with
    | Some before ->
      let after = modify t w c q.selector change before in
      (Some (with_score before before.doc), Some (with_score before after), { matched = 1; modified = (if after == before.doc then 0 else 1); upserted = None })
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
    | (Deleted | Command _), _ -> None
    | (Inserted doc | Replaced doc), _ -> Some (Codec.decode doc)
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
  if before <> None || after <> None then Catalog.changed w c ?before:old ?after ();
  w.log <- Oplog.copy t.log w.txn e

let enter_all t (w : work) c (index : Catalog.index) ~id doc =
  let e = Index.entries index.spec doc in
  if Key.is_unique index.spec then check_unique w index ~id doc e.keys;
  note t w c index e;
  List.iter (enter w index ~id) e.keys;
  (* one with words has been written since, and has the right ones *)
  let is_new (text : Text_index.t) = text.number (Text_writer.table w.txn index.table) id = None in
  let tell_all text = Option.iter (fun document -> tell w index text ~id (Some document)) (Key.text_document index.spec text ~id doc) in
  Option.iter (fun text -> if is_new text then tell_all text) index.spec.text

let enter_again t (w : work) c index id =
  Option.iter (fun raw -> enter_all t w c index ~id (Raw.decode raw)) (Option.bind (Catalog.table w c) (fun records -> Store.find w.txn records id))

let has_twice (w : work) c (index : Catalog.index) ~key ~id =
  let doc = Raw.decode (Option.get (Store.find w.txn (Option.get (Catalog.table w c)) id)) in
  duplicate w index.spec (Key.values index.spec doc ~of_key:(fun k -> String.equal (Index.shorten k) key))

(* a part of what makes a new index of texts faster, and whether that is all of it *)
let tidy (w : work) (index : Catalog.index) (text : Text_index.t) =
  Catalog.write_texts w;
  text.tidy (Text_writer.writable w.txn index.table)

(* so many bytes of documents, or a few more *)
let at_a_time = 1024 * 1024

let fill t (w : work) c (index : Catalog.index) ~from =
  Option.bind (Catalog.table w c) @@ fun records ->
  let scan, close = Store.walk w.txn records { lo = from; hi = None } and decode = Raw.decode ?only:(Key.reads index.spec) in
  (* where the documents lie, so nothing is written before all are read *)
  let size = ref 0 in
  let read (raw : Raw.t) = size := !size + raw.size; (Raw.key raw, decode raw) in
  let rec batches found = if !size >= at_a_time || Scan.at_end scan then found else batches (List.rev_append (List.map read (Scan.next scan None ~most:50)) found) in
  let found = batches [] in
  let at_end = Scan.at_end scan in
  close ();
  List.iter (fun (id, doc) -> Catalog.keep_pace w; enter_all t w c index ~id doc) (List.rev found);
  let next = match found with (id, _) :: _ -> id ^ "\000" | [] -> from in
  let is_done = at_end && Option.fold ~none:true ~some:(tidy w index) index.spec.text in
  if is_done then None else Some next
