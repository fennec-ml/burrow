open Query

type resource = Cluster | Everything | Collections of { db : string; name : string } | Buckets of { db : string; name : string }
type t = { resource : resource; actions : string list }

let on db name actions = { resource = Collections { db; name }; actions }
let on_cluster actions = { resource = Cluster; actions }

(* ---- as documents ------------------------------------------------------------------------------------ *)

let known =
  String.split_on_char ' '
    "addShard allCollectionStats analyze analyzeShardKey anyAction appendOplogNote applicationMessage applyOps auditConfigure authSchemaUpgrade \
     bypassDefaultMaxTimeMS bypassDocumentValidation bypassWriteBlockingMode changeCustomData changeOwnCustomData changeOwnPassword changePassword \
     changeStream checkMetadataConsistency cleanupOrphaned cleanupStructuredEncryptionData clearJumboFlag collMod collStats compact \
     compactStructuredEncryptionData configureQueryAnalyzer connPoolStats connPoolSync containerDelete containerInsert convertToCapped createCollection \
     createDatabase createIndex createRole createSearchIndexes createUser cursorInfo dbCheck dbHash dbStats diagLogging dropCollection dropConnections \
     dropDatabase dropIndex dropRole dropSearchIndex dropUser enableProfiler enableSharding exportCollection find flushRouterConfig forceUUID fsync \
     getClusterParameter getCmdLineOpts getDatabaseVersion getDefaultRWConcern getLog getParameter getShardMap getShardVersion \
     getTransitionToDedicatedConfigServerStatus grantRole hostInfo importCollection indexStats inprog insert internal invalidateUserCache \
     issueDirectShardOperations killAnyCursor killAnySession killCursors killop listCachedAndActiveUsers listClusterCatalog listCollections listDatabases \
     listExtensions listIndexes listSampledQueries listSearchIndexes listSessions listShards logRotate moveChunk moveCollection netstat oidcListKeys \
     oidcRefreshKeys oidReset operationMetrics performRawDataOperations planCacheIndexFilter planCacheRead planCacheWrite querySettings queryStatsRead \
     queryStatsReadTransformed readBackupFile refineCollectionShardKey reIndex remove removeShard renameCollection renameCollectionSameDB repairDatabase \
     replSetConfigure replSetGetConfig replSetGetStatus replSetHeartbeat replSetResizeOplog replSetStateChange reshardCollection resync revokeRole \
     rewriteCollection rotateCertificates serverStatus setAuthenticationRestriction setClusterParameter setDefaultRWConcern \
     setFeatureCompatibilityVersion setParameter setUserWriteBlockMode shardDrainingStatus shardedDataDistribution shardingState shutdown splitChunk \
     splitVector storageDetails top touch trafficRecord transitionFromDedicatedConfigServer transitionToDedicatedConfigServer unlock unshardCollection \
     update updateSearchIndex useTenant useUUID validate viewRole viewUser"

let bson t =
  let resource : (string * Bson.t) list =
    match t.resource with
    | Cluster -> [ ("cluster", Bool true) ]
    | Everything -> [ ("anyResource", Bool true) ]
    | Collections { db; name } -> [ ("db", String db); ("collection", String name) ]
    | Buckets { db; name } -> [ ("db", String db); ("system_buckets", String name) ]
  in
  Bson.doc [ ("resource", Bson.doc resource); ("actions", Array (List.map Bson.str t.actions)) ]

let fields =
  let resource = Fields.(make [ ("cluster", Truth); ("anyResource", Truth); ("db", Text); ("collection", Text); ("system_buckets", Text) ]) in
  Fields.(make ~needed:[ "resource"; "actions" ] [ ("resource", Part resource); ("actions", Each Text) ])

let resource_of (doc : Bson.t) =
  let whole name (v : Bson.t) resource =
    if v <> Bool true then Refused.refuse 2 "resource: {%s: false} must be true" name;
    match List.filter (fun (other, _) -> other <> name) (Bson.fields doc) with
    | [] -> resource
    | (other, _) :: _ -> Refused.refuse 2 "resource: {%s: true} conflicts with resource type '%s'" name other
  in
  let said = Bson.get doc and text = Fields.text doc in
  match (said "cluster", said "anyResource", text "db", text "collection", text "system_buckets") with
  | Some v, _, _, _, _ -> whole "cluster" v Cluster
  | _, Some v, _, _, _ -> whole "anyResource" v Everything
  | _, _, Some db, Some name, None -> Collections { db; name }
  | _, _, Some db, None, Some name -> Buckets { db; name }
  | _, _, None, Some _, _ -> Refused.refuse 2 "resource {collection: '...'} must include 'db' field as well"
  | _ -> Refused.refuse 2 "resource pattern must contain 'collection' or 'systemBuckets' specifier"

let given d =
  let action = function
    | Bson.String action when List.mem action known -> action
    | v -> Refused.refuse 2 "Unknown action type in privilege set: '%s'" (match v with String s -> s | v -> Message.value v)
  in
  match (resource_of (Fields.object_ d "resource"), List.map action (Fields.list d "actions")) with
  | _, [] -> Refused.refuse 2 "'actions' field of privilege resource must not be empty"
  | resource, actions -> { resource; actions }

let kept d =
  match resource_of (Fields.object_ d "resource") with
  | resource -> Some { resource; actions = List.filter_map (function Bson.String action -> Some action | _ -> None) (Fields.list d "actions") }
  | exception Refused.Refused _ -> None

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
  let there = function Collections c -> c.db = db || (c.db = "" && of_users db) | Everything -> true | Cluster | Buckets _ -> false in
  Hashtbl.fold (fun resource actions found -> found || (there resource && not (Names.is_empty actions))) rights false
