open Js

(* the last one means nothing any more, in MongoDB either *)
let known =
  [ "name"; "unique"; "sparse"; "partialFilterExpression"; "expireAfterSeconds"; "wildcardProjection"; "2dsphereIndexVersion"; "bits"; "min"; "max"; "background" ]

let create c keys options =
  Choices.only known options;
  let keys = if is keys "string" || is_array keys then Choices.sort keys else Value.document keys in
  if Query.Text_index.is_one (Bson.fields keys) then Refused.refuse 67 "there are no text indexes in this package";
  let given = Choices.shape options in
  let spec = Query.Key.of_description (Document (("key", keys) :: Bson.fields given)) in
  Minimongo.ensure_index (Lists.data c) ~name:spec.name ~keys:spec.keys ~unique:spec.unique ~sparse:spec.sparse
    ?partial:(Option.map fst spec.partial) ?expire_after:spec.expire_after ~options:(spec.options @ spec.listed);
  (* a driver answers what it has asked for, although the one on the _id keeps its name *)
  match Bson.get_string given "name" with Some name -> name | None -> Query.Key.usual_name keys

let drop c name =
  if String.equal name Query.Key.id.name then Refused.refuse 72 "cannot drop _id index";
  Minimongo.drop_index (Lists.data c) ~name

let all c = List.map (fun spec -> Bson.Document (Query.Key.description spec)) (Query.Key.id :: Minimongo.indexes (Lists.data c))
