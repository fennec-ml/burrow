open Query

type index = { spec : Key.spec; entries : int; multikey : bool; wrong : string list }
type t = { documents : int; unreadable : int; invalid : int; wrong : string list; indexes : index list }

let is_sound (t : t) = t.wrong = [] && List.for_all (fun (i : index) -> i.wrong = []) t.indexes
let say what n = if n = 0 then [] else [ Printf.sprintf "%s: %d" what n ]

type counted = { index : Catalog.index; mutable right : int; mutable missing : int; mutable unnoted : int }

let look (w : _ Catalog.work) ~place doc counted =
  let table = Catalog.to_read w counted.index in
  match Index.entries counted.index.spec doc with
  | { keys; arrays; cut } ->
    let there, missing = List.partition (fun key -> Store.get w.txn table (key ^ place) = Some place) keys in
    counted.right <- counted.right + List.length there;
    counted.missing <- counted.missing + List.length missing;
    if not (Catalog.knows counted.index ~arrays ~cut) then counted.unnoted <- counted.unnoted + 1
  | exception Refused.Refused _ -> counted.missing <- counted.missing + 1

(* what no document has asked for is of none *)
let result (w : _ Catalog.work) { index; right; missing; unnoted } =
  let entries = Store.entries w.txn (Catalog.to_read w index) in
  { spec = index.spec;
    entries;
    multikey = List.exists (( <> ) 0) index.arrays;
    wrong = say "missing entries" missing @ say "entries of no document" (entries - right) @ say "documents with an array or a long value that is not noted" unnoted }

let collection (w : _ Catalog.work) (c : Catalog.collection) =
  let counted = List.filter_map (fun i -> if Catalog.usable w i then Some { index = i; right = 0; missing = 0; unnoted = 0 } else None) c.indexes in
  let documents = ref 0 and unreadable = ref 0 and invalid = ref 0 and misplaced = ref 0 in
  let by_id = Place.by_id w c and fits doc = Option.fold ~none:true ~some:(fun v -> Validation.judge v doc = Fits) c.validation in
  let one (place, bytes) =
    if !documents mod 256 = 0 then Catalog.keep_pace w;
    incr documents;
    match Codec.decode bytes with
    | doc ->
      if by_id && Index.id ?collation:c.collation (Option.value ~default:Bson.Null (Bson.get doc "_id")) <> place then incr misplaced;
      if not (fits doc) then incr invalid;
      List.iter (look w ~place doc) counted
    | exception Codec.Malformed _ -> incr unreadable
  in
  Option.iter (fun records -> Seq.iter one (Store.entries_of w.txn records Store.everything)) (Catalog.table w c);
  { documents = !documents;
    unreadable = !unreadable;
    invalid = !invalid;
    wrong = say "documents that cannot be read" !unreadable @ say "documents that do not lie where their _id says" !misplaced;
    indexes = List.map (result w) counted }
