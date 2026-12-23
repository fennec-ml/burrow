open Js

let of_id = Bson.doc [ ("v", Int 2); ("key", Bson.doc [ ("_id", Int 1) ]); ("name", String "_id_") ]

let create c keys options =
  Choices.only [ "name"; "unique"; "sparse"; "partialFilterExpression"; "expireAfterSeconds"; "2dsphereIndexVersion"; "bits"; "min"; "max" ] options;
  let keys = if is keys "string" || is_array keys then Choices.sort keys else Value.document keys in
  let spec = Query.Key.of_description (Document (("key", keys) :: Bson.fields (Choices.shape options))) in
  Minimongo.ensure_index (Lists.data c) ~name:spec.name ~keys:spec.keys ~unique:spec.unique ~sparse:spec.sparse
    ?partial:(Option.map fst spec.partial) ?expire_after:spec.expire_after ~options:spec.options;
  spec.name

let drop c name =
  if String.equal name "_id_" then Refused.refuse 72 "cannot drop _id index";
  Minimongo.drop_index (Lists.data c) ~name

let all c = of_id :: List.map (fun spec -> Bson.Document (Query.Key.description spec)) (Minimongo.indexes (Lists.data c))
