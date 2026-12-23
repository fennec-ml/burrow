open Query

let has_ids (c : Catalog.collection) = c.name <> Kind.profile
let by_id w c = match Catalog.kind w c with Capped _ -> false | Ordinary | View _ | Clustered _ | Series _ -> true

let numbered n =
  let key = Bytes.create 8 in
  Bytes.set_int64_be key 0 (Int64.of_int n);
  Bytes.unsafe_to_string key

let number key = Int64.to_int (String.get_int64_be key 0)

let next t w (c : Catalog.collection) id =
  match Catalog.kind w c with
  | Ordinary | Clustered _ | Series _ -> Index.id ?collation:c.collation id
  | Capped _ -> Id.check id; numbered (Catalog.tally t w c).next
  | View _ -> Refused.refuse 166 "%s is a view, not a collection" c.name

let find (w : _ Catalog.work) (c : Catalog.collection) id =
  if by_id w c then Some (Index.id ?collation:c.collation id)
  else
    let key = Index.shorten (Key.key (Key.id_in c.collation) [ id ]) in
    let first (index : Catalog.index) = Seq.uncons (Store.entries_of w.txn index.table ~most:1 (Plan.point key)) in
    let index = List.find_opt (fun (i : Catalog.index) -> i.spec.name = Key.id.name) c.indexes in
    Option.map (fun ((_, place), _) -> place) (Option.bind index first)
