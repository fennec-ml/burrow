open Query

let ids = Key.spec ~name:"_id_" (Bson.doc [ ("_id", Bson.Int 1) ])
let unique (index : Key.spec) = index.unique || index.name = ids.name
let by_id w c = match Catalog.kind w c with Capped _ -> false | Ordinary | View _ | Clustered _ | Series _ -> true

let numbered n =
  let key = Bytes.create 8 in
  Bytes.set_int64_be key 0 (Int64.of_int n);
  Bytes.unsafe_to_string key

let number key = Int64.to_int (String.get_int64_be key 0)

let next t w (c : Catalog.collection) id =
  match Catalog.kind w c with
  | Ordinary | Clustered _ | Series _ -> Index.id id
  | Capped _ -> Id.check id; numbered (Catalog.tally t w c).next
  | View _ -> Refused.refuse 166 "%s is a view, not a collection" c.name

let find (w : _ Catalog.work) (c : Catalog.collection) id =
  if by_id w c then Some (Index.id id)
  else
    let index = List.find (fun (i : Catalog.index) -> i.spec.name = ids.name) c.indexes in
    let key = Index.key index.spec [ id ] in
    match List.of_seq (Store.entries_of w.txn index.table ~most:1 { lo = key; hi = Index.successor key }) with (_, place) :: _ -> Some place | [] -> None
