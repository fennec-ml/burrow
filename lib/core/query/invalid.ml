let why = ref (fun ?collation:(_ : Collation.t option) ~rule:(_ : Bson.t) (_ : Bson.t) -> "")

let refuse ?collation ~rule doc =
  let id = match Bson.get doc "_id" with Some id -> Bson.to_string id | None -> "new" in
  raise (Refused.Refused (Refused.failed_validation, "Document failed validation: " ^ id ^ !why ?collation ~rule doc))
