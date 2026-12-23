open Privilege

let reading = [ "changeStream"; "collStats"; "dbHash"; "dbStats"; "find"; "killCursors"; "listCollections"; "listIndexes"; "planCacheRead" ]

let writing =
  reading
  @ [ "convertToCapped"; "createCollection"; "createIndex"; "dropCollection"; "dropIndex"; "insert"; "remove"; "renameCollectionSameDB"; "update" ]

let looking_after =
  [ "bypassDocumentValidation"; "collMod"; "collStats"; "compact"; "convertToCapped"; "createCollection"; "createIndex"; "dbStats"; "dropCollection";
    "dropDatabase"; "dropIndex"; "enableProfiler"; "listCollections"; "listIndexes"; "planCacheIndexFilter"; "planCacheRead"; "planCacheWrite"; "reIndex";
    "renameCollectionSameDB"; "storageDetails"; "validate" ]

let managing_users =
  [ "changeCustomData"; "changePassword"; "createRole"; "createUser"; "dropRole"; "dropUser"; "grantRole"; "revokeRole"; "setAuthenticationRestriction";
    "viewRole"; "viewUser" ]

let restoring = [ "bypassDocumentValidation"; "collMod"; "convertToCapped"; "createCollection"; "createIndex"; "dropCollection"; "insert" ]
let profile = [ "convertToCapped"; "createCollection"; "dropCollection" ] @ reading

let watching_the_cluster =
  [ "connPoolStats"; "getCmdLineOpts"; "getDefaultRWConcern"; "getLog"; "getParameter"; "getShardMap"; "hostInfo"; "inprog"; "listDatabases"; "listSessions";
    "listShards"; "netstat"; "replSetGetConfig"; "replSetGetStatus"; "serverStatus"; "shardingState"; "top"; "useUUID" ]

let managing_the_cluster =
  [ "appendOplogNote"; "applicationMessage"; "getClusterParameter"; "getDefaultRWConcern"; "listSessions"; "listShards"; "replSetConfigure";
    "replSetGetConfig"; "replSetGetStatus"; "replSetStateChange"; "resync"; "setClusterParameter"; "setDefaultRWConcern"; "setFeatureCompatibilityVersion" ]

let managing_the_host =
  [ "applicationMessage"; "compact"; "connPoolSync"; "dropConnections"; "fsync"; "invalidateUserCache"; "killAnyCursor"; "killAnySession"; "killop";
    "logRotate"; "replSetResizeOplog"; "resync"; "rotateCertificates"; "setParameter"; "shutdown"; "touch"; "unlock" ]

(* There are no shards here. But who may look after them may see which collections there are. *)
let sharding =
  [ "analyzeShardKey"; "enableSharding"; "moveCollection"; "refineCollectionShardKey"; "reshardCollection"; "rewriteCollection"; "unshardCollection" ]

let sharding_and_more = sharding @ [ "clearJumboFlag"; "configureQueryAnalyzer"; "moveChunk"; "splitChunk"; "splitVector" ]

(* ---- the roles ----------------------------------------------------------------------------------------- *)

let read db = [ on db "" reading; on db "system.js" reading ]
let read_write db = [ on db "" writing; on db "system.js" writing ]
let db_admin db = [ on db "" looking_after; on db "system.profile" profile ]
let user_admin db = [ on db "" managing_users ]
let list_databases = on_cluster [ "listDatabases" ]

let user_admin_any =
  let found = "createIndex" :: "dropIndex" :: reading in
  user_admin "" @ user_admin "local" @ user_admin "config"
  @ [ on_cluster [ "invalidateUserCache"; "listDatabases"; "viewUser" ]; on "admin" "system.users" found; on "admin" "system.roles" found;
      on "admin" "system.version" reading ]

let cluster_monitor =
  read "config" @ read "local"
  @ [ on_cluster watching_the_cluster; on "" "" [ "collStats"; "dbStats"; "indexStats" ]; on "config" "" [ "indexStats" ]; on "local" "" [ "indexStats" ];
      on "local" "system.replset" [ "find" ]; on "" "system.profile" [ "find" ] ]

let cluster_manager =
  let writing = [ "insert"; "remove"; "update" ] in
  read "config"
  @ [ on_cluster managing_the_cluster; on "" "" sharding_and_more; on "config" "" writing; on "local" "" writing; on "local" "system.replset" reading ]

let host_manager = [ on_cluster managing_the_host; on "" "" [ "killCursors" ] ]

let backup =
  let find names = List.map (fun (db, name) -> on db name [ "find" ]) names in
  [ { resource = Everything; actions = [ "collStats"; "listCollections"; "listIndexes" ] };
    on_cluster [ "appendOplogNote"; "getParameter"; "listDatabases"; "serverStatus"; "useUUID" ]; on "config" "settings" [ "insert"; "update" ] ]
  @ find
      [ ("", ""); ("config", ""); ("local", ""); ("", "system.js"); ("", "system.users"); ("", "system.profile"); ("admin", "system.roles");
        ("admin", "system.version") ]

let restore =
  [ on "" "" (restoring @ managing_users); on "local" "" restoring; on "config" "" restoring; on "" "system.js" restoring;
    on "admin" "system.version" ("find" :: restoring); on "" "system.users" ("find" :: "remove" :: "update" :: restoring);
    on "admin" "system.roles" [ "createIndex" ];
    on "admin" "tempusers" [ "find" ]; on "admin" "temproles" [ "find" ]; { resource = Everything; actions = [ "listCollections" ] };
    on_cluster [ "applyOps"; "forceUUID"; "getParameter"; "useUUID" ] ]

let cluster_admin = cluster_monitor @ cluster_manager @ host_manager @ [ on "" "" [ "dropDatabase" ] ]

let root =
  read_write "" @ db_admin "" @ user_admin_any @ cluster_admin @ backup @ restore @ [ { resource = Everything; actions = [ "validate" ] } ]

let of_each =
  [ ("read", read); ("readWrite", read_write); ("dbAdmin", db_admin); ("dbOwner", fun db -> read_write db @ db_admin db @ user_admin db);
    ("userAdmin", user_admin);
    ("enableSharding", fun _ -> [ on "" "" sharding; on_cluster [ "enableSharding" ] ]) ]

let of_admin =
  [ ("readAnyDatabase", list_databases :: read ""); ("readWriteAnyDatabase", list_databases :: read_write "");
    ("dbAdminAnyDatabase", list_databases :: db_admin ""); ("userAdminAnyDatabase", user_admin_any); ("clusterMonitor", cluster_monitor);
    ("clusterManager", cluster_manager); ("hostManager", host_manager); ("clusterAdmin", cluster_admin); ("backup", backup); ("restore", restore);
    ("root", root) ]

let privileges (r : Role.t) =
  let found =
    match List.assoc_opt r.role of_each with
    | Some of_database -> Some (of_database r.db)
    | None -> if r.db = "admin" then List.assoc_opt r.role of_admin else None
  in
  Option.map merge found

let is r = privileges r <> None

let all ~db =
  let named (role, _) = Role.make role ~db in
  List.map named of_each @ if db = "admin" then List.map named of_admin else []
