open Query

let commands =
  [ "find"; "count"; "aggregate"; "getMore"; "killCursors"; "insert"; "update"; "delete"; "findAndModify"; "bulkWrite"; "create"; "collMod"; "drop"; "dropDatabase";
    "renameCollection"; "listCollections"; "listDatabases"; "createIndexes"; "listIndexes"; "dropIndexes"; "endSessions"; "refreshSessions"; "commitTransaction";
    "abortTransaction"; "hello"; "ping"; "explain" ]

(* the fields of these that are not in it, or of something inside of them *)
let not_fields =
  [ ("find", "", [ "min"; "max"; "returnKey"; "showRecordId"; "tailable"; "awaitData"; "oplogReplay"; "noCursorTimeout"; "mirrored"; "readOnce"; "term" ]);
    ("count", "", [ "fields" ]);
    ("aggregate", "", [ "explain"; "isMapReduceCommand" ]);
    ("getMore", "", [ "term" ]);
    ("update", "updates", [ "sort" ]);
    ("create", "", [ "size"; "max"; "storageEngine"; "flags"; "changeStreamPreAndPostImages" ]);
    ("collMod", "", [ "dryRun"; "changeStreamPreAndPostImages" ]);
    ("collMod", "index", [ "unique"; "prepareUnique"; "forceNonUnique" ]);
    ("createIndexes", "", [ "ignoreUnknownIndexOptions" ]);
    ("listCollections", "", [ "includePendingDrops" ]);
    ("listIndexes", "", [ "includeBuildUUIDs"; "includeIndexBuildInfo" ]) ]

let not_stages =
  [ "$currentOp"; "$indexStats"; "$listLocalSessions"; "$listSessions"; "$planCacheStats"; "$listSearchIndexes"; "$fill"; "$search"; "$searchMeta"; "$vectorSearch" ]

let refuse format = Refused.refuse 323 format
let said = function Bson.Document ((name, _) :: _) -> name | _ -> ""

let rec pipeline stages = List.iter stage stages

and stage : Bson.t -> unit = function
  | Document [ (name, _) ] when List.mem name not_stages -> refuse "%s is not allowed with 'apiStrict: true' in API Version 1" name
  | Document [ ("$collStats", spec) ] ->
    if List.exists (fun (name, _) -> name <> "count") (Bson.fields spec) then refuse "only the 'count' option to $collStats is supported in API Version 1"
  | Document [ ("$facet", parts) ] -> List.iter (fun (name, _) -> pipeline (Fields.list parts name)) (Bson.fields parts)
  | Document [ (("$lookup" | "$unionWith"), spec) ] -> pipeline (Fields.list spec "pipeline")
  | _ -> ()

let check_fields ~name cmd (command, inside, fields) =
  let one part = List.iter (fun (field, _) -> if List.mem field fields then refuse "BSON field '%s' is not allowed with apiStrict:true." field) (Bson.fields part) in
  if command = name then
    match if inside = "" then Some cmd else Bson.get cmd inside with Some (Array parts) -> List.iter one parts | Some part -> one part | None -> ()

let check_strict ~name cmd =
  let said = said cmd in
  if not (List.mem name commands) then
    refuse
      "Provided apiStrict:true, but the command %s is not in API Version 1. Information on supported commands and migrations in API Version 1 can be found at https://dochub.mongodb.org/core/manual-versioned-api."
      said;
  if said <> name then refuse "Command invocation with name '%s' is not allowed in 'apiStrict' mode, use '%s' instead" said name;
  List.iter (check_fields ~name cmd) not_fields;
  pipeline (Fields.list cmd "pipeline")

let check ~needed ~name cmd =
  match Fields.text cmd "apiVersion" with
  | Some "1" -> if Fields.flag cmd "apiStrict" then check_strict ~name cmd
  | Some version -> Refused.refuse 322 "API version must be \"1\", not \"%s\"" version
  | None when Fields.there cmd "apiStrict" || Fields.there cmd "apiDeprecationErrors" ->
    Refused.refuse 4886600 "Provided apiStrict and/or apiDeprecationErrors without passing apiVersion"
  | None -> if needed then Refused.refuse 498870 "The apiVersion parameter is required, please configure your MongoClient's API version"

(* ---- from one command to the next ---------------------------------------------------------------------- *)

let asked cmd = Bson.Document (List.filter (fun (name, _) -> List.mem name [ "apiVersion"; "apiStrict"; "apiDeprecationErrors" ]) (Bson.fields cmd))

let check_same cmd ~by before =
  let now = asked cmd in
  if now <> before then Refused.refuse 347 "API parameter mismatch: %s used params %s, %s used %s" (said cmd) (Shown.value now) by (Shown.value before)
