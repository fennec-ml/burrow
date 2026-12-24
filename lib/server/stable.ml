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
    ("bulkWrite", "nsInfo", [ "collectionUUID" ]);
    ("create", "", [ "size"; "max"; "storageEngine"; "flags"; "changeStreamPreAndPostImages" ]);
    ("collMod", "", [ "dryRun"; "changeStreamPreAndPostImages" ]);
    ("collMod", "index", [ "unique"; "prepareUnique"; "forceNonUnique" ]);
    ("createIndexes", "", [ "ignoreUnknownIndexOptions" ]);
    ("listCollections", "", [ "includePendingDrops" ]);
    ("listIndexes", "", [ "includeBuildUUIDs"; "includeIndexBuildInfo" ]) ]

let not_stages =
  [ "$currentOp"; "$indexStats"; "$listLocalSessions"; "$listSessions"; "$planCacheStats"; "$listSearchIndexes"; "$fill"; "$search"; "$searchMeta"; "$vectorSearch";
    "$changeStreamSplitLargeEvent"; "$listClusterCatalog"; "$listMqlEntities"; "$listSampledQueries"; "$querySettings"; "$queryStats"; "$score"; "$rankFusion";
    "$scoreFusion" ]

let not_of_a_stream = [ "showExpandedEvents"; "showSystemEvents"; "showRawUpdateDescription" ]

let not_expressions =
  [ "$bottom"; "$bottomN"; "$top"; "$topN"; "$createObjectId"; "$createUUID"; "$currentDate"; "$encStrContains"; "$encStrEndsWith"; "$encStrNormalizedEq";
    "$encStrStartsWith"; "$sigmoid"; "$similarityCosine"; "$similarityDotProduct"; "$similarityEuclidean"; "$subtype" ]

let not_meta =
  [ "textScore"; "indexKey"; "score"; "scoreDetails"; "searchScore"; "searchHighlights"; "searchScoreDetails"; "searchRootDocumentId"; "searchSequenceToken"; "stream";
    "changeStreamControlEvent" ]

let refuse format = Refused.refuse 323 format
let refuse_name name = refuse "%s is not allowed with 'apiStrict: true' in API Version 1" name
let said = function Bson.Document ((name, _) :: _) -> name | _ -> ""

(* ---- expressions, conditions and stages ------------------------------------------------------------------- *)

let rec expression : Bson.t -> unit = function
  | Document [ ("$literal", _) ] -> ()
  | Document [ ("$meta", String field) ] when List.mem field not_meta -> refuse "Provided apiStrict is true with an unstable meta field \"%s\"" field
  | Document fields -> List.iter (fun (name, v) -> if List.mem name not_expressions then refuse_name name else expression v) fields
  | Array l -> List.iter expression l
  | _ -> ()

(* what is in it besides is compared as it is *)
let rec condition : Bson.t -> unit = function
  | Document fields -> List.iter (fun (name, v) -> if name = "$expr" then expression v else condition v) fields
  | Array l -> List.iter condition l
  | _ -> ()

(* {total: {$sum: ...}}: what makes one value of many can have the name of an expression that is not in it *)
let made_of_many fields =
  let made (name, v) = if name = "$minMaxScaler" then refuse_name name else expression v in
  List.iter (fun (_, v) -> List.iter made (Bson.fields v)) fields

let rec stages : Bson.t -> unit = function Array l -> List.iter stage l | _ -> ()

and stage : Bson.t -> unit = function
  | Document [ (name, _) ] when List.mem name not_stages -> refuse_name name
  | Document [ ("$collStats", spec) ] ->
    if List.exists (fun (name, _) -> name <> "count") (Bson.fields spec) then refuse "only the 'count' option to $collStats is supported in API Version 1"
  | Document [ ("$changeStream", spec) ] ->
    let one (name, _) = if List.mem name not_of_a_stream then refuse "The '%s' parameter to $changeStream is not supported in API Version 1" name in
    List.iter one (Bson.fields spec)
  | Document [ ("$match", v) ] -> condition v
  | Document [ ("$facet", parts) ] -> List.iter (fun (_, part) -> stages part) (Bson.fields parts)
  | Document [ ("$group", spec) ] ->
    let id, many = List.partition (fun (name, _) -> name = "_id") (Bson.fields spec) in
    List.iter (fun (_, v) -> expression v) id;
    made_of_many many
  | Document [ (("$bucket" | "$bucketAuto" | "$setWindowFields" | "$lookup" | "$unionWith" | "$merge" | "$geoNear"), (Document _ as spec)) ] ->
    List.iter part (Bson.fields spec)
  | Document [ (_, spec) ] -> expression spec
  | _ -> ()

and part = function
  | "output", v -> made_of_many (Bson.fields v)
  | ("pipeline" | "whenMatched"), v -> stages v
  | "query", v -> condition v
  | _, v -> expression v

(* where they are: in a command, or in each of the statements in it *)
let inside =
  [ ("find", "", [ ("filter", condition); ("projection", expression); ("sort", expression); ("let", expression) ]);
    ("count", "", [ ("query", condition) ]);
    ("aggregate", "", [ ("pipeline", stages); ("let", expression) ]);
    ("update", "updates", [ ("q", condition); ("u", stages) ]);
    ("delete", "deletes", [ ("q", condition) ]);
    ("findAndModify", "", [ ("query", condition); ("fields", expression); ("update", stages) ]);
    ("create", "", [ ("pipeline", stages); ("validator", condition) ]);
    ("collMod", "", [ ("pipeline", stages); ("validator", condition) ]) ]

(* ---- a command -------------------------------------------------------------------------------------------- *)

let parts cmd inside = match if inside = "" then Some cmd else Bson.get cmd inside with Some (Array parts) -> parts | Some part -> [ part ] | None -> []

let check_fields ~name cmd (command, inside, fields) =
  let one (field, _) = if List.mem field fields then refuse "BSON field '%s' is not allowed with apiStrict:true." field in
  if command = name then List.iter (fun part -> List.iter one (Bson.fields part)) (parts cmd inside)

let check_inside ~name cmd =
  let one part (field, look) = Option.iter look (Bson.get part field) in
  List.iter (fun (command, inside, looks) -> if command = name then List.iter (fun part -> List.iter (one part) looks) (parts cmd inside)) inside

let is_strict cmd = Fields.flag cmd "apiStrict"

let check_strict ~name cmd =
  let said = said cmd in
  if not (List.mem name commands) then
    refuse
      "Provided apiStrict:true, but the command %s is not in API Version 1. Information on supported commands and migrations in API Version 1 can be found at https://dochub.mongodb.org/core/manual-versioned-api."
      said;
  if said <> name then refuse "Command invocation with name '%s' is not allowed in 'apiStrict' mode, use '%s' instead" said name;
  List.iter (check_fields ~name cmd) ((name, "", [ "collectionUUID" ]) :: not_fields);
  check_inside ~name cmd

let check ~needed ~name cmd =
  match Fields.text cmd "apiVersion" with
  | Some "1" -> if is_strict cmd then check_strict ~name cmd
  | Some version -> Refused.refuse 322 "API version must be \"1\", not \"%s\"" version
  | None when Fields.there cmd "apiStrict" || Fields.there cmd "apiDeprecationErrors" ->
    Refused.refuse 4886600 "Provided apiStrict and/or apiDeprecationErrors without passing apiVersion"
  | None -> if needed then Refused.refuse 498870 "The apiVersion parameter is required, please configure your MongoClient's API version"

(* ---- from one command to the next ---------------------------------------------------------------------- *)

let asked cmd = Bson.Document (List.filter (fun (name, _) -> List.mem name [ "apiVersion"; "apiStrict"; "apiDeprecationErrors" ]) (Bson.fields cmd))

let check_same cmd ~by before =
  let now = asked cmd in
  if now <> before then Refused.refuse 347 "API parameter mismatch: %s used params %s, %s used %s" (said cmd) (Message.value now) by (Message.value before)
