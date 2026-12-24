open Query

let has_ids (c : Catalog.collection) = c.name <> Kind.profile
let by_id w c = match Catalog.kind w c with Capped _ -> false | Ordinary | View _ | Clustered _ | Series _ -> true

let ids w (c : Catalog.collection) : Beside.ids = if not (by_id w c) then Numbers else if Option.is_none c.collation then Own else Collated

(* where the document of an entry lies *)
let of_entry (key, beside) = match Beside.id ~key beside with Some id -> id | None -> raise Store.Damaged

(* no key of an _id begins with a zero *)
let shown key : Bson.t = if key.[0] = '\000' then Int64 (Int64.of_int (Store.number key)) else Binary { subtype = 0; data = key }

let next t w (c : Catalog.collection) id =
  match Catalog.kind w c with
  | Ordinary | Clustered _ | Series _ -> Id.check id; Index.id ?collation:c.collation id
  | Capped _ -> Id.check id; Store.numbered (Catalog.tally t w c).next
  | View _ -> Refused.refuse 166 "%s is a view, not a collection" c.name

let find (w : _ Catalog.work) (c : Catalog.collection) id =
  if by_id w c then Some (Index.id ?collation:c.collation id)
  else
    let key = Index.shorten (Key.key (Key.id_in c.collation) [ id ]) in
    let first index = Seq.uncons (Store.entries_of w.txn (Catalog.to_read w index) ~most:1 (Plan.point key)) in
    let index = List.find_opt (fun (i : Catalog.index) -> i.spec.name = Key.id.name) c.indexes in
    Option.map (fun (entry, _) -> of_entry entry) (Option.bind index first)
