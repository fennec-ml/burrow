type 'o t = { document : Bson.t; decode : Bson.t -> ('o, Sift.error list) result }

let v ~fields ~decode = { document = Bson.Document fields; decode }
let to_bson p = p.document
let decode p document = p.decode document

(* the [_id] is named, and not only no longer left out: alone, a [$slice] cuts its list and leaves all other fields in *)
let with_id p = Bson.Document (("_id", Bson.Int 1) :: List.filter (fun (name, _) -> name <> "_id") (Bson.fields p.document))
