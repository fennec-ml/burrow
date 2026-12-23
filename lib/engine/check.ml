open Query

type index = { spec : Key.spec; entries : int; multikey : bool; wrong : string list }
type t = { documents : int; unreadable : int; invalid : int; wrong : string list; indexes : index list }

let is_sound (t : t) = t.wrong = [] && List.for_all (fun (i : index) -> i.wrong = []) t.indexes
let say what n = if n = 0 then [] else [ Printf.sprintf "%s: %d" what n ]

type counted = { index : Catalog.index; mutable right : int; mutable missing : int; mutable unnoted : int; mutable damaged : bool }

let look (w : _ Catalog.work) ~place doc counted =
  let table = Catalog.to_read w counted.index in
  let { Index.keys; arrays; cut } = Index.entries counted.index.spec doc in
  let there, missing = List.partition (fun key -> Store.get w.txn table (key ^ place) = Some place) keys in
  counted.right <- counted.right + List.length there;
  counted.missing <- counted.missing + List.length missing;
  if not (Catalog.knows counted.index ~arrays ~cut) then counted.unnoted <- counted.unnoted + 1

let look w ~place doc counted =
  if not counted.damaged then
    try look w ~place doc counted with
    | Refused.Refused _ -> counted.missing <- counted.missing + 1
    | Store.Damaged -> counted.damaged <- true

(* what no document has asked for is of none, if all were asked *)
let result (w : _ Catalog.work) ~all { index; right; missing; unnoted; damaged } =
  let entries = Store.entries w.txn (Catalog.to_read w index) in
  let strange = if all && not damaged then entries - right else 0 in
  { spec = index.spec;
    entries;
    multikey = List.exists (( <> ) 0) index.arrays;
    wrong =
      (if damaged then [ "a part of it cannot be read, for the file is damaged" ] else [])
      @ say "missing entries" missing @ say "entries of no document" strange @ say "documents with an array or a long value that is not noted" unnoted }

let collection (w : _ Catalog.work) (c : Catalog.collection) =
  let counted = List.filter_map (fun i -> if Catalog.usable w i then Some { index = i; right = 0; missing = 0; unnoted = 0; damaged = false } else None) c.indexes in
  let documents = ref 0 and unreadable = ref 0 and invalid = ref 0 and misplaced = ref 0 in
  let by_id = Place.by_id w c and fits doc = Option.fold ~none:true ~some:(fun v -> Validation.judge v doc = Fits) c.validation in
  let one (place, bytes) =
    if !documents mod 256 = 0 then Catalog.keep_pace w;
    incr documents;
    match Codec.decode bytes with
    | doc ->
      if by_id && Index.id (Option.value ~default:Bson.Null (Bson.get doc "_id")) <> place then incr misplaced;
      if not (fits doc) then incr invalid;
      List.iter (look w ~place doc) counted
    | exception Codec.Malformed _ -> incr unreadable
  in
  (* nobody gets to those that are behind a damaged page *)
  let all records =
    match Seq.iter one (Store.entries_of w.txn records Store.everything) with
    | () -> true
    | exception Store.Damaged -> unreadable := !unreadable + Int.max 1 (Store.entries w.txn records - !documents); false
  in
  let all = Option.fold ~none:true ~some:all (Catalog.table w c) in
  { documents = !documents;
    unreadable = !unreadable;
    invalid = !invalid;
    wrong = say "documents that cannot be read" !unreadable @ say "documents that do not lie where their _id says" !misplaced;
    indexes = List.map (result w ~all) counted }
