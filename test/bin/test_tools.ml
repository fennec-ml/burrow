(* MongoDB's own tools take a database out and bring it back, with all there can be in one. *)

open Started

let commands =
  {|
{"create": "people", "collation": {"locale": "de", "strength": 2}, "validator": {"name": {"$type": "string"}}, "validationAction": "warn"}
{"create": "last", "capped": true, "size": 100000, "max": 2}
{"create": "days", "clusteredIndex": {"key": {"_id": 1}, "unique": true}}
{"create": "measured", "timeseries": {"timeField": "at", "metaField": "sensor", "granularity": "minutes"}, "expireAfterSeconds": 1000000000}
{"create": "grown_up", "viewOn": "people", "pipeline": [{"$match": {"age": {"$gte": 18}}}], "collation": {"locale": "de", "strength": 2}}
{"create": "watched", "changeStreamPreAndPostImages": {"enabled": true}}
{"insert": "people", "documents": [{"_id": 1, "name": "Ada", "age": 36, "at": {"type": "Point", "coordinates": [13, 52]}}, {"_id": 2, "name": 7, "age": 3}]}
{"insert": "last", "documents": [{"_id": 3}, {"_id": 1}, {"_id": 2}]}
{"insert": "days", "documents": [{"_id": {"$date": "2026-12-24T06:00:00Z"}, "n": 1}]}
{"insert": "measured", "documents": [{"at": {"$date": "2026-12-24T06:00:00Z"}, "sensor": 1, "v": 20.5}, {"at": {"$date": "2026-12-24T06:01:00Z"}, "sensor": 1, "v": 21}]}
{"insert": "fs.files", "documents": [{"_id": {"$oid": "507f1f77bcf86cd799439011"}, "length": {"$numberLong": "3"}, "chunkSize": 261120, "filename": "abc"}]}
{"insert": "fs.chunks", "documents": [{"_id": 1, "files_id": {"$oid": "507f1f77bcf86cd799439011"}, "n": 0, "data": {"$binary": {"base64": "YWJj", "subType": "00"}}}]}
{"insert": "types", "documents": [{"_id": {"$minKey": 1}, "a": {"$numberDouble": "NaN"}, "b": {"$numberLong": "9007199254740993"}, "c": {"$numberDecimal": "1E+6000"}, "d": null, "e": {"$regularExpression": {"pattern": "a", "options": "i"}}, "f": {"$timestamp": {"t": 5, "i": 7}}, "g": {"$code": "x", "$scope": {"x": 1}}, "h": [1, [true, {}]], "i": {"$maxKey": 1}}]}
{"createIndexes": "people", "indexes": [{"key": {"name": 1, "age": -1}, "name": "both", "unique": true}, {"key": {"age": 1}, "name": "some", "partialFilterExpression": {"age": {"$gt": 3}}}, {"key": {"at": "2dsphere"}, "name": "place", "collation": {"locale": "simple"}}]}
{"createIndexes": "types", "indexes": [{"key": {"d": 1}, "name": "d", "expireAfterSeconds": 60}, {"key": {"b": "hashed"}, "name": "b"}, {"key": {"$**": 1}, "name": "all", "wildcardProjection": {"h": 0}}, {"key": {"e": "text"}, "name": "words", "default_language": "german"}, {"key": {"c": 1}, "name": "c", "sparse": true, "hidden": true}]}
{"createIndexes": "measured", "indexes": [{"key": {"v": 1}, "name": "v"}]}
{"createRole": "teller", "privileges": [{"resource": {"db": "shop", "collection": "people"}, "actions": ["find"]}], "roles": []}
|}

let fill ask =
  List.iter (fun line -> if line <> "" then ignore (ask "shop" (Bson.fields (Ejson.of_string line)))) (String.split_on_char '\n' commands);
  ignore (ask "admin" [ ("createUser", s "clerk"); ("pwd", s "a test"); ("roles", Bson.array [ d [ ("role", s "teller"); ("db", s "shop") ] ]) ])

let batch answer = match get "cursor.firstBatch" answer with Array docs -> docs | _ -> []

let described ask =
  let is_own info = get "name" info <> s "system.views" in
  let collection info =
    let name = get "name" info in
    let indexes = if get "type" info = s "view" then [] else batch (ask "shop" [ ("listIndexes", name) ]) in
    let documents = batch (ask "shop" [ ("find", name); ("sort", d [ ("_id", i 1); ("at", i 1) ]) ]) in
    let by_name a b = Bson.compare (get "name" a) (get "name" b) in
    Bson.array [ name; get "options" info; Bson.array (List.sort by_name indexes); Bson.array documents ]
  in
  Bson.array (List.sort Bson.compare (List.map collection (List.filter is_own (batch (ask "shop" [ ("listCollections", i 1) ])))))

let on_path name = List.exists (fun dir -> Sys.file_exists (Filename.concat dir name)) (String.split_on_char ':' (Sys.getenv "PATH"))

let run tool args =
  let out = Filename.concat (directory ()) "out" in
  let code = Sys.command (Filename.quote_command tool args ~stdout:out ~stderr:out) in
  check_eq (tool ^ ": " ^ read out) ~expected:0 ~got:code

let%test_unit "mongodump and mongorestore" =
  if not (on_path "mongodump" && on_path "mongorestore") then skip "needs mongodump and mongorestore";
  let archive = "--archive=" ^ Filename.concat (directory ()) "all" in
  let as_it_was =
    serving [ "--memory" ] @@ fun _ port ->
    with_client port fill;
    run "mongodump" [ "--port"; string_of_int port; archive ];
    with_client port described
  in
  check_eq "all of them" ~expected:9 ~got:(match as_it_was with Array l -> List.length l | _ -> 0);
  serving [ "--memory" ] @@ fun _ port ->
  run "mongorestore" [ "--port"; string_of_int port; archive ];
  is "there is the same" as_it_was (with_client port described);
  with_client port ~login:("clerk", "a test") (fun ask -> is "and who may read it" (i 2) (get "n" (ask "shop" [ ("count", s "people") ])))
