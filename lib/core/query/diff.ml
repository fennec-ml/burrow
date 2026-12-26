let id_to_string : Bson.t -> string = function String s | Object_id s -> s | v -> Bson.to_string v
let doc_id d = match Bson.get d "_id" with Some id -> id_to_string id | None -> ""

let fields_without_id d =
  match Bson.fields d with
  | ("_id", _) :: rest -> Bson.Document rest
  | fields -> Bson.Document (List.filter (fun (name, _) -> name <> "_id") fields)

let merge_doc base ~updated ~removed =
  let old = Bson.fields base in
  let kept =
    List.filter_map
      (fun (name, v) -> if List.mem name removed then None else Some (name, Option.value ~default:v (Bson.field name updated)))
      old
  in
  Bson.Document (kept @ List.filter (fun (name, _) -> not (List.mem_assoc name old) || List.mem name removed) updated)

(* Most documents that were changed have the same names in the same order, and what is behind the change is the same by ==. *)
let diff_fields ~old_doc ~new_doc =
  let rec go set before after =
    match (before, after) with
    | _ when before == after -> (List.rev set, [])
    | (name, v) :: before, ((other, w) as field) :: after when String.equal name other ->
      go (if Bson.same v w || name = "_id" then set else field :: set) before after
    | _ ->
      let same (name, v) = name = "_id" || match Bson.field name before with Some was -> Bson.same was v | None -> false in
      let gone (name, _) = if name = "_id" || List.mem_assoc name after then None else Some name in
      (List.rev_append set (List.filter (fun field -> not (same field)) after), List.filter_map gone before)
  in
  go [] (Bson.fields old_doc) (Bson.fields new_doc)

let%fixture doc keys =
  Bson.doc (List.fold_left (fun fields n -> let name = string_of_int (n mod 8) in if List.mem_assoc name fields then fields else (name, Bson.int n) :: fields) [] keys)

let%fixture sorted d = List.sort compare (Bson.fields d)

let%prop "what one tells, the other applies" = fun (before : int list) (after : int list) ->
  let old_doc = doc before and new_doc = doc after in
  let updated, removed = diff_fields ~old_doc ~new_doc in
  sorted (merge_doc old_doc ~updated ~removed) = sorted new_doc

let%prop "nothing changed, nothing told" = fun (keys : int list) -> diff_fields ~old_doc:(doc keys) ~new_doc:(doc keys) = ([], [])

let%test "a kind of number is a change, the id is not" =
  let old_doc = Bson.doc [ ("_id", Int 1); ("n", Int 1) ] and new_doc = Bson.doc [ ("_id", Int 2); ("n", Float 1.) ] in
  diff_fields ~old_doc ~new_doc = ([ ("n", Bson.Float 1.) ], [])
