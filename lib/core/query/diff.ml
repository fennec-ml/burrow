let id_to_string : Bson.t -> string = function String s | Object_id s -> s | v -> Bson.to_string v
let doc_id d = match Bson.get d "_id" with Some id -> id_to_string id | None -> ""
let fields_without_id d = Bson.Document (List.filter (fun (name, _) -> name <> "_id") (Bson.fields d))

let merge_doc base ~updated ~removed =
  let old = Bson.fields base in
  let kept =
    List.filter_map
      (fun (name, v) -> if List.mem name removed then None else Some (name, Option.value ~default:v (Bson.field name updated)))
      old
  in
  Bson.Document (kept @ List.filter (fun (name, _) -> not (List.mem_assoc name old) || List.mem name removed) updated)

let diff_fields ~old_doc ~new_doc =
  let before = Bson.fields old_doc and after = Bson.fields new_doc in
  let same (name, v) = name = "_id" || match Bson.field name before with Some was -> Bson.same was v | None -> false in
  let gone (name, _) = name <> "_id" && not (List.mem_assoc name after) in
  (List.filter (fun f -> not (same f)) after, List.filter_map (fun f -> if gone f then Some (fst f) else None) before)
