open Query

type t = { store : Store.t; catalog : Catalog.t; log : Oplog.t; notes : Store.db Lazy.t }
type work = [ `W ] Catalog.work
type updated = { matched : int; modified : int; upserted : Bson.t option }

(* What is there is only read, which waits for nobody: another process may be writing, and take its time. Where something is missing it is made. If two
   do that at once, the second one finds it there when it is its turn. *)
let rec open_ ?log:new_with ~bell store =
  let all txn =
    let catalog = Catalog.open_ ~bell store txn in
    let log = Oplog.open_ ?new_with store txn in
    let notes = Store.existing txn "_notes" in
    Store.share_tables txn;
    match (catalog, log, notes) with
    | Some catalog, Some log, Some notes -> Some { store; catalog; log; notes = Lazy.from_val notes }
    | _ -> None
  in
  match Store.read store all with
  | Some t -> t
  | None ->
    Store.write store (fun txn -> Catalog.make txn; Oplog.make ?new_with store txn; ignore (Store.db txn "_notes"));
    open_ ?log:new_with ~bell store

let id_of doc = Option.value ~default:Bson.Null (Bson.get doc "_id")

let validate (w : work) (c : Catalog.collection) ?before doc =
  match c.validation with
  | None -> ()
  | Some _ when w.unchecked -> ()
  | Some v when w.misfit = None && Validation.takes_all v -> ()
  | Some v -> (
    let doc = Lazy.force doc in
    match Validation.judge v ?before doc with
    | Fits -> ()
    | Taken -> if Validation.is_told v then Option.iter (fun tell -> tell doc) w.misfit
    | Not_taken ->
      w.invalid <- Some doc;
      Invalid.refuse ?collation:c.collation ~rule:(Option.value ~default:(Bson.Document []) (Validation.rule v)) doc)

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

(* ---- single documents ---------------------------------------------------------------------------------- *)

let new_id () = Bson.Object_id (Id.object_id ())

(* a document that is there: the key it lies under, its bytes, and how well it answers a [$text] if somebody asks for that *)
type found = { key : string; doc : Bson.t; size : int; score : float option }

let found ?score (raw : Raw.t) = { key = Raw.key raw; doc = Raw.decode raw; size = raw.size; score }

let replace t (w : work) c ~before:({ key; doc = before; size; _ } : found) ?delta doc =
  Catalog.claim w c key;
  let encoded = Limits.encode Update doc in
  validate w c ~before (Lazy.from_val doc);
  let entries = Entries.of_change w c ~check:true ~id:key ~before ~after:(doc, Lazy.from_val encoded) () in
  Store.put w.txn (records t w c) key encoded;
  Entries.write t.catalog w c ~id:key entries;
  Capped.grown t.catalog w c (String.length encoded - size);
  log t w c ~id:(id_of before) ~was:before (match delta with Some delta -> Changed delta | None -> Replaced encoded);
  Catalog.changed w c (Live.written ~before ~after:doc)

let delete t (w : work) c { key; doc; size; _ } =
  Catalog.claim w c key;
  let entries = Entries.of_change w c ~check:false ~id:key ~before:doc () in
  Option.iter (fun records -> ignore (Store.del w.txn records key)) (Catalog.table w c);
  Entries.write t.catalog w c ~id:key entries;
  Capped.grown t.catalog w c (-size);
  log t w c ~id:(id_of doc) ~was:doc Deleted;
  Catalog.changed w c (Live.written ~before:doc)

let rec make_room t w c = match Capped.too_much t.catalog w c with Some oldest -> delete t w c (found oldest); make_room t w c | None -> ()

(* [doc] is what [encoded] says, for who has to read it. *)
let enter t (w : work) (c : Catalog.collection) ~id ~key ~encoded doc =
  validate w c doc;
  let there () = Option.is_some (Reader.get w c id ~give:ignore) in
  let twice () = Entries.duplicate w (Key.id_in c.collation) [ id ] in
  if Option.is_some w.guard && not (there ()) then Catalog.claim w c key;
  let entries = try Entries.of_new w c ~check:true ~id:key doc ~encoded with Refused.Refused (11000, _) when there () -> twice () in
  let records = records t w c in
  if not (Store.add w.txn records key encoded) then begin Entries.forget entries; twice () end;
  if Index.id_is_cut key then Catalog.note_long_ids t.catalog w c;
  Entries.write t.catalog w c ~id:key entries;
  Capped.entered t.catalog w c (String.length encoded);
  log t w c ~id (Inserted encoded);
  Catalog.changed w c (fun () -> Live.written ~after:(Lazy.force doc) ());
  make_room t w c

let add t (w : work) (c : Catalog.collection) way ?(make_id = new_id) doc =
  let id, doc = if Place.has_ids c then Id.given ~make:make_id doc else (Bson.Null, doc) in
  let key = Place.next t.catalog w c id in
  enter t w c ~id ~key ~encoded:(Limits.encode way doc) (Lazy.from_val doc);
  id

let insert t w c ?make_id doc = add t w c Insert ?make_id (if w.Catalog.verbatim then doc else Calendar.stamp doc)

let insert_arranged t w c encoded =
  let id = id_of (Codec.decode_fields [ "_id" ] encoded) in
  let key = Place.next t.catalog w c id in
  Limits.check_size Insert encoded;
  enter t w c ~id ~key ~encoded (lazy (Codec.decode encoded))

(* ---- by selector ------------------------------------------------------------------------------------------ *)

let nothing = Bson.Document []

let within (c : Catalog.collection) vars = Vars.within c.collation (Option.value ~default:Vars.none vars)

let query ?(sort = nothing) ~(vars : Vars.t) ~multi selector : Observer.query =
  let all = Observer.matching ~limit:(if multi then 0 else 1) selector in
  if not (Scored.asks sort) then { all with order = Sorter.compile ~vars sort; collation = vars.collation }
  else
    let near = Matcher.near selector in
    let beside = Scored.of_find [] ~is_near:(Option.is_some near) ~sort nothing in
    let vars = { vars with meta = (if Matcher.has_text selector then Scored.text else beside) } in
    { all with
      order = Sorter.compile ~vars sort; collation = vars.collation; scored = Option.is_some (Matcher.text selector) && Scored.is_asked sort;
      tell = Option.bind near (fun near -> Scored.told_by beside ~nearest:Geo.nearest near.centre near.field) }

(* One that is asked for by its id is found without an index. *)
let settle (w : work) c (q : Observer.query) =
  if w.gathered <> [] && not (Place.by_id w c && Matcher.id ?collation:c.collation q.selector <> None) then Catalog.settle w

let target w c q =
  settle w c q;
  match Reader.find w c { q with limit = 1 } ~give:found with [] -> None | it :: _ -> Some it

(* No more than a batch of them is in memory at the same time, however many there are. *)
let each_target (w : work) c (q : Observer.query) f =
  let rec go from =
    let batch () = Reader.next w c q ~writing:true ~from ~docs:256 ~bytes:Limits.largest ~give:found ~size:(fun it -> it.size) in
    let found, rest = Store.briefly w.txn batch in
    List.iter (fun it -> Catalog.keep_pace w; f it) found;
    if rest <> None then go rest
  in
  if q.limit = 1 then Option.iter f (target w c q) else (settle w c q; go None)

let modify t w c selector change (before : found) =
  let position = if Modifier.positional change then Matcher.position selector before.doc else None in
  let after = Modifier.apply ?position change before.doc in
  let delta () = if Oplog.kept t.log then Modifier.delta ?position change ~before:before.doc ~after else None in
  if after != before.doc then replace t w c ~before ?delta:(delta ()) after;
  after

let upsert t w c ?make_id selector change =
  (* where there is no collection nobody has looked for an index *)
  if Matcher.near selector <> None && Catalog.table w c = None then Plan.nothing_near ();
  let doc = Modifier.insert change selector in
  let id = add t w c Upsert ?make_id doc in
  (Bson.Document (("_id", id) :: List.remove_assoc "_id" (Bson.fields doc)), { matched = 0; modified = 0; upserted = Some id })

let update t w c ~multi ~upsert:wanted ?sort ?filters ?vars ?make_id selector change =
  let vars = within c vars in
  let change = Modifier.compile ~vars ?filters ~verbatim:w.Catalog.verbatim change in
  let selector = Matcher.compile ~vars selector in
  if wanted then Modifier.check_upsert selector;
  if multi then Modifier.check_many change;
  let matched = ref 0 and modified = ref 0 in
  each_target w c (query ?sort ~vars ~multi selector) (fun before ->
      incr matched;
      if modify t w c selector change before != before.doc then incr modified);
  if !matched = 0 && wanted then snd (upsert t w c ?make_id selector change) else { matched = !matched; modified = !modified; upserted = None }

let remove t w c ~multi ?vars selector =
  let vars = within c vars and removed = ref 0 in
  each_target w c (query ~vars ~multi (Matcher.compile ~vars selector)) (fun it -> delete t w c it; incr removed);
  !removed

let find_and_modify t w c (q : Observer.query) ~upsert:wanted ?filters ?vars ?make_id what =
  let found = target w c q and told it = Observer.told q (Scored.put it.score it.doc) in
  match (what, found) with
  | `Remove, None -> (None, None, { matched = 0; modified = 0; upserted = None })
  | `Remove, Some it -> delete t w c it; (Some (told it), None, { matched = 1; modified = 1; upserted = None })
  | `Update change, _ -> (
    let change = Modifier.compile ~vars:(within c vars) ?filters ~verbatim:w.Catalog.verbatim change in
    if wanted then Modifier.check_upsert q.selector;
    match found with
    | Some before ->
      let after = modify t w c q.selector change before in
      let found = told before in
      (Some found, Some (Scored.carry found after), { matched = 1; modified = (if after == before.doc then 0 else 1); upserted = None })
    | None when wanted -> let doc, updated = upsert t w c ?make_id q.selector change in (None, Some doc, updated)
    | None -> (None, None, { matched = 0; modified = 0; upserted = None }))

let merge t w c merging =
  if Option.is_some (Catalog.series w c) then
    Refused.refuse 1074330 "Cannot find index to verify that join fields will be unique: Timeseries collections cannot have unique indexes";
  let update selector change =
    match target w c (query ~vars:Vars.none ~multi:false selector) with
    | Some before -> Option.iter (fun change -> ignore (modify t w c selector (Lazy.force change) before)) change; true
    | None -> false
  in
  Output.merge_into { collation = c.collation; indexes = Reader.indexes w c; insert = (fun d -> ignore (insert t w c d)); update } merging

(* ---- what was written elsewhere ------------------------------------------------------------------------- *)

type copy = { size : int; encoded : string Lazy.t; bson : Bson.t Lazy.t }

let copy_of (raw : Raw.t) = { size = raw.size; encoded = lazy (Raw.document raw); bson = lazy (Raw.decode raw) }

let put_in_place t (w : work) (c : Catalog.collection) ~key ?rows before after =
  let bson = Option.map (fun copy -> Lazy.force copy.bson) and size = Option.fold ~none:0 ~some:(fun copy -> copy.size) in
  let entries =
    match (before, after) with
    | None, Some { encoded; bson; _ } -> Entries.of_new w c ~check:false ~id:key bson ~encoded:(Lazy.force encoded)
    | _ when c.indexes = [] -> Entries.none
    | _ ->
      let after = Option.map (fun copy -> (Lazy.force copy.bson, copy.encoded)) after in
      Entries.of_change w c ~check:false ~id:key ?before:(bson before) ?after ?rows ()
  in
  (match after with
   | Some { encoded; _ } ->
     Store.put w.txn (Catalog.create t.catalog w c) key (Lazy.force encoded);
     if Index.id_is_cut key then Catalog.note_long_ids t.catalog w c;
     if before = None then Capped.entered t.catalog w c (size after) else Capped.grown t.catalog w c (size after - size before)
   | None ->
     Option.iter (fun records -> ignore (Store.del w.txn records key)) (Catalog.table w c);
     Capped.grown t.catalog w c (-size before));
  Entries.write t.catalog w c ~id:key entries;
  if before <> None || after <> None then Catalog.changed w c (fun () -> Live.written ?before:(bson before) ?after:(bson after) ());
  entries

let measured w (c : Catalog.collection) id before rows =
  match Catalog.series w c with
  | Some series ->
    let bucket, added = Bucket.with_rows series id before (Codec.decode rows) in
    (Bucket.document bucket, lazy (Measured.of_new ~id bucket.meta added))
  | None -> Refused.refuse 47 "the log has measurements for what is no time series: %s" c.name

(* As it was written elsewhere. A document has the same place there and here only where they lie by their ids. *)
let replay t (w : work) (e : Oplog.entry) =
  let c = Catalog.collection t.catalog e.ns in
  let before = Reader.get w c e.id ~give:found in
  let made doc = let encoded = Codec.encode doc in Some { size = String.length encoded; encoded = lazy encoded; bson = lazy doc } in
  let after, rows =
    match (e.what, before) with
    | (Deleted | Command _), _ -> (None, None)
    | (Inserted doc | Replaced doc), _ -> (made (Codec.decode doc), None)
    | Measured rows, _ -> let doc, rows = measured w c e.id (Option.map (fun it -> it.doc) before) rows in (made doc, Some rows)
    | Changed delta, Some it -> (made (Delta.apply delta it.doc), None)
    | Changed _, None -> Refused.refuse 47 "the log changes a document that is not here: %s in %s" (Bson.to_string e.id) e.ns
  in
  let key = match before with Some it -> it.key | None -> Place.next t.catalog w c e.id in
  let was (it : found) = { size = it.size; encoded = lazy (Codec.encode it.doc); bson = lazy it.doc } in
  ignore (put_in_place t w c ~key ?rows (Option.map was before) after);
  w.log <- Oplog.copy t.log w.txn e
