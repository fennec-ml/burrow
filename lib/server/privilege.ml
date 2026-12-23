open Query

type resource = Cluster | Everything | Collections of { db : string; name : string }
type t = { resource : resource; actions : string list }

let on db name actions = { resource = Collections { db; name }; actions }
let on_cluster actions = { resource = Cluster; actions }

(* ---- as documents ------------------------------------------------------------------------------------ *)

let known =
  String.split_on_char ' '
    "addShard allCollectionStats analyze analyzeShardKey anyAction appendOplogNote applicationMessage applyOps auditConfigure authSchemaUpgrade \
     bypassDefaultMaxTimeMS bypassDocumentValidation bypassWriteBlockingMode changeCustomData changeOwnCustomData changeOwnPassword changePassword \
     changeStream checkMetadataConsistency cleanupOrphaned clearJumboFlag collMod collStats compact configureQueryAnalyzer connPoolStats connPoolSync \
     convertToCapped createCollection createDatabase createIndex createRole createSearchIndexes createUser cursorInfo dbCheck dbHash dbStats diagLogging \
     dropCollection dropConnections dropDatabase dropIndex dropRole dropSearchIndex dropUser enableProfiler enableSharding exportCollection find \
     flushRouterConfig forceUUID fsync getClusterParameter getCmdLineOpts getDatabaseVersion getDefaultRWConcern getLog getParameter getShardMap \
     getShardVersion grantRole hostInfo importCollection indexStats inprog insert internal invalidateUserCache killAnyCursor killAnySession killCursors \
     killop listCachedAndActiveUsers listClusterCatalog listCollections listDatabases listIndexes listSampledQueries listSearchIndexes listSessions \
     listShards logRotate moveChunk moveCollection netstat operationMetrics performRawDataOperations planCacheIndexFilter planCacheRead planCacheWrite \
     querySettings queryStatsRead queryStatsReadTransformed reIndex readBackupFile refineCollectionShardKey remove removeShard renameCollection \
     renameCollectionSameDB repairDatabase replSetConfigure replSetGetConfig replSetGetStatus replSetHeartbeat replSetResizeOplog replSetStateChange \
     reshardCollection resync revokeRole rotateCertificates serverStatus setAuthenticationRestriction setClusterParameter setDefaultRWConcern \
     setFeatureCompatibilityVersion setParameter setUserWriteBlockMode shardedDataDistribution shardingState shutdown splitChunk splitVector storageDetails \
     top touch trafficRecord unlock unshardCollection update updateSearchIndex useTenant useUUID validate viewRole viewUser"

let bson t =
  let resource : (string * Bson.t) list =
    match t.resource with
    | Cluster -> [ ("cluster", Bool true) ]
    | Everything -> [ ("anyResource", Bool true) ]
    | Collections { db; name } -> [ ("db", String db); ("collection", String name) ]
  in
  Bson.doc [ ("resource", Bson.doc resource); ("actions", Array (List.map Bson.str t.actions)) ]

let of_bson d =
  let r = Fields.object_ d "resource" in
  let resource =
    match (Fields.flag r "cluster", Fields.flag r "anyResource", Fields.text r "db", Fields.text r "collection") with
    | true, _, None, None -> Cluster
    | _, true, None, None -> Everything
    | false, false, Some db, Some name -> Collections { db; name }
    | _ -> Refused.refuse 2 "resource pattern must contain 'collection' or 'systemBuckets' specifier"
  in
  let action = function
    | Bson.String action when List.mem action known -> action
    | v -> Refused.refuse 2 "Unknown action type in privilege set: '%s'" (match v with String s -> s | v -> Shown.value v)
  in
  match List.map action (Fields.list d "actions") with
  | [] -> Refused.refuse 2 "'actions' field of privilege resource must not be empty"
  | actions -> { resource; actions }

(* ---- many ------------------------------------------------------------------------------------------------ *)

let merge privileges =
  let add all p =
    let join q = if q.resource <> p.resource then q else { q with actions = q.actions @ List.filter (fun a -> not (List.mem a q.actions)) p.actions } in
    if List.exists (fun q -> q.resource = p.resource) all then List.map join all else all @ [ p ]
  in
  List.fold_left add [] privileges

let without privileges taken =
  let left p =
    let gone = List.concat_map (fun q -> if q.resource = p.resource then q.actions else []) taken in
    match List.filter (fun a -> not (List.mem a gone)) p.actions with [] -> None | actions -> Some { p with actions }
  in
  List.filter_map left privileges

(* ---- asking ------------------------------------------------------------------------------------------------- *)

module Names = Set.Make (String)

type rights = (resource, Names.t) Hashtbl.t

let rights privileges =
  let all = Hashtbl.create 16 in
  let add p =
    let had = Option.value ~default:Names.empty (Hashtbl.find_opt all p.resource) in
    Hashtbl.replace all p.resource (Names.add_seq (List.to_seq p.actions) had)
  in
  List.iter add privileges;
  all

let has rights action resource =
  match Hashtbl.find_opt rights resource with Some actions -> Names.mem action actions || Names.mem "anyAction" actions | None -> false

let on_the_cluster rights action = has rights action Cluster || has rights action Everything

(* "every database" are those of the users: these two have to be named *)
let of_users db = db <> "local" && db <> "config"
let of_every_collection rights ~db action = has rights action (Collections { db; name = "" }) || (of_users db && has rights action (Collections { db = ""; name = "" }))
let on_database rights ~db action = of_every_collection rights ~db action || has rights action Everything
let is_system name = String.starts_with ~prefix:"system." name

(* the resources that a collection is part of *)
let around ~db ~name =
  let whole = if is_system name then [] else Collections { db; name = "" } :: (if of_users db then [ Collections { db = ""; name = "" } ] else []) in
  whole @ [ Collections { db; name }; Collections { db = ""; name }; Everything ]

let on_collection rights ~db ~name action = List.exists (has rights action) (around ~db ~name)
let something_on rights ~db ~name = List.exists (Hashtbl.mem rights) (around ~db ~name)

let somewhere_in rights ~db =
  let there = function Collections c -> c.db = db || (c.db = "" && of_users db) | Everything -> true | Cluster -> false in
  Hashtbl.fold (fun resource actions found -> found || (there resource && not (Names.is_empty actions))) rights false
