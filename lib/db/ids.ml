open Query

let make () = Bson.String (Id.random_id ())

let given doc =
  match Bson.get doc "_id" with
  | Some id -> (Diff.id_to_string id, doc)
  | None -> let id = make () in (Diff.id_to_string id, Bson.Document (("_id", id) :: Bson.fields doc))

(* the selector or the change can say what it is *)
let is_said ?filters selector change =
  match Modifier.insert (Modifier.compile ?filters change) (Matcher.compile selector) with
  | doc -> Bson.get doc "_id" <> None
  | exception Refused.Refused _ -> true (* the server says why *)

let upserted ?filters selector change =
  if is_said ?filters selector change then change
  else
    let doc = Bson.doc and id = make () in
    let kept = doc [ ("$ifNull", Bson.array [ Bson.str "$_id"; id ]) ] in
    match change with
    | Array stages -> Bson.Array (stages @ [ doc [ ("$set", doc [ ("_id", kept) ]) ] ])
    | Document ((name, _) :: _ as operators) when Bson.is_operator_key name ->
      let others = match List.assoc_opt "$setOnInsert" operators with Some d -> Bson.fields d | None -> [] in
      Document (("$setOnInsert", Document (("_id", id) :: others)) :: List.remove_assoc "$setOnInsert" operators)
    | whole -> Bson.array [ doc [ ("$replaceWith", doc [ ("$mergeObjects", Bson.array [ doc [ ("_id", kept) ]; doc [ ("$literal", whole) ] ]) ]) ] ]

let for_server : Backend.write -> Backend.write = function
  | Update ({ upsert = true; _ } as u) -> Update { u with change = upserted ~filters:u.filters u.selector u.change }
  | Replace { selector; document; upsert = true } ->
    Update { selector; change = upserted selector document; multi = false; upsert = true; filters = [] }
  | w -> w
