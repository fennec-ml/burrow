open Query
open Need

type rule = Free | Logged_in | Needs of (Ask.t -> Need.t list)

let on_cluster action = Needs (fun _ -> [ On_cluster action ])
let on_database action = Needs (fun ask -> [ On_database { db = ask.db; action } ])
let own ask = at ask.Ask.db (Ask.collection ask)
let on_collection action = Needs (fun ask -> [ own ask action ])
let without_checking (ask : Ask.t) = if Fields.flag ask.cmd "bypassDocumentValidation" then [ own ask "bypassDocumentValidation" ] else []

(* ---- pipelines ----------------------------------------------------------------------------------------- *)

let place db (v : Bson.t) =
  match v with
  | String name -> Some (db, name)
  | v -> Option.map (fun name -> (Option.value ~default:db (Fields.text v "db"), name)) (Fields.text v "coll")

let into db v actions = match place db v with Some (db, name) -> List.map (at db name) actions | None -> []

(* What there is and is kept is an update as well. What cannot be is refused by others, whoever asks for it. *)
let merges spec =
  let inserts = match Bson.get spec "whenNotMatched" with None | Some (String "insert") -> [ "insert" ] | Some _ -> [] in
  match Bson.get spec "whenMatched" with
  | Some (String "fail") -> inserts
  | Some (String "keepExisting") when inserts = [] -> []
  | _ -> "update" :: inserts

(* what a stage reads besides the collection that the pipeline goes over, and what it writes *)
let rec of_stage db (stage : Bson.t) =
  let reads v = match place db v with Some (db, name) -> [ at db name "find" ] | None -> [] in
  let from spec name = match Bson.get spec name with Some v -> reads v | None -> [] in
  match stage with
  | Document [ (("$lookup" | "$graphLookup"), spec) ] -> from spec "from" @ of_stages db (Fields.list spec "pipeline")
  | Document [ ("$unionWith", spec) ] -> reads spec @ of_stages db (Fields.list spec "pipeline")
  | Document [ ("$facet", Document parts) ] -> List.concat_map (function _, Bson.Array stages -> of_stages db stages | _ -> []) parts
  | Document [ ("$out", v) ] -> into db v [ "insert"; "remove" ]
  | Document [ ("$merge", (String _ as v)) ] -> into db v (merges (Document []))
  | Document [ ("$merge", spec) ] -> into db (Option.value ~default:Bson.Null (Bson.get spec "into")) (merges spec)
  | _ -> []

and of_stages db stages = List.concat_map (of_stage db) stages

(* what belongs to others than who asks *)
let of_others (ask : Ask.t) spec action =
  let others = List.exists (fun user -> Sessions.owner user <> ask.peer.owner) (Fields.list spec "users") in
  if Fields.flag spec "allUsers" || others then [ On_cluster action ] else []

(* a pipeline can begin with something else than the documents of its collection *)
let begins (ask : Ask.t) db name : Bson.t list -> Need.t list = function
  | Document [ ("$changeStream", spec) ] :: _ ->
    let db = if Fields.flag spec "allChangesForCluster" then "" else db in
    [ at db name "changeStream"; at db name "find" ]
  | Document [ ("$collStats", _) ] :: _ -> [ at db name "collStats" ]
  | Document [ ("$indexStats", _) ] :: _ -> [ at db name "indexStats" ]
  | Document [ ("$planCacheStats", _) ] :: _ -> [ at db name "planCacheRead" ]
  | Document [ ("$currentOp", spec) ] :: _ -> of_others ask spec "inprog"
  | Document [ (("$listLocalSessions" | "$listSessions"), spec) ] :: _ -> of_others ask spec "listSessions"
  | Document [ ("$documents", _) ] :: _ -> []
  | _ -> [ at db name "find" ]

let pipeline (ask : Ask.t) =
  let stages = Fields.list ask.cmd "pipeline" in
  let name = match Bson.get ask.cmd ask.name with Some (String name) -> name | _ -> "" in
  begins ask ask.db name stages @ of_stages ask.db stages @ if Pipelines.writes ask then without_checking ask else []

(* ---- writing -------------------------------------------------------------------------------------------- *)

let updates ask =
  let upserts = List.exists (fun u -> Fields.flag u "upsert") (Fields.list ask.Ask.cmd "updates") in
  (own ask "update" :: if upserts then [ own ask "insert" ] else []) @ without_checking ask

let changes_one (ask : Ask.t) =
  let writes = if Fields.flag ask.cmd "remove" then [ "remove" ] else if Fields.flag ask.cmd "upsert" then [ "update"; "insert" ] else [ "update" ] in
  List.map (own ask) ("find" :: writes) @ without_checking ask

let bulk (ask : Ask.t) =
  let places = Array.of_list (Bulk.namespaces ask) and checked = not (Fields.flag ask.cmd "bypassDocumentValidation") in
  let one op =
    match Bson.fields op with
    | (what, v) :: _ -> (
      let actions = match what with "delete" -> [ "remove" ] | "update" when Fields.flag op "upsert" -> [ "update"; "insert" ] | what -> [ what ] in
      match Fields.whole v with
      | Some i when i >= 0 && i < Array.length places ->
        let db, name = places.(i) in
        List.map (at db name) (if checked then actions else "bypassDocumentValidation" :: actions)
      | _ -> [])
    | [] -> []
  in
  List.sort_uniq compare (List.concat_map one (Fields.list ask.cmd "ops"))

(* ---- collections ----------------------------------------------------------------------------------------- *)

(* Who can read the view that they make or change must be able to read what it shows: or else it would show them more than they may see. *)
let shows (ask : Ask.t) =
  match Bson.get ask.cmd "viewOn" with
  | Some (String source) when is_met ask (own ask "find") -> at ask.db source "find" :: of_stages ask.db (Fields.list ask.cmd "pipeline")
  | _ -> []

let creates (ask : Ask.t) = One_of [ own ask "createCollection"; own ask "insert" ] :: shows ask

let changes (ask : Ask.t) =
  let change = own ask "collMod" and is_there = Fields.there ask.cmd in
  if is_met ask change && is_there "viewOn" <> is_there "pipeline" then
    Refused.refuse 72 "Must specify both 'viewOn' and 'pipeline' when modifying a view and auth is enabled";
  change :: shows ask

let copies (ask : Ask.t) =
  let into = Option.value ~default:"" (Fields.text ask.cmd "toCollection") in
  [ own ask "find"; at ask.db into "insert"; at ask.db into "createIndex"; at ask.db into "convertToCapped" ]

(* Within a database there is a right to do just this, but not to give what one may not see the name of something that one may. Who could do it by hand
   needs no such right. *)
let renames (ask : Ask.t) =
  let db, name = Collections.renamed ask and into_db, into = Collections.renamed_to ask in
  let sees name = is_met ask (at db name "find") and is_usual name = not (String.starts_with ~prefix:"system." name) in
  let over = if Fields.flag ask.cmd "dropTarget" then [ at into_db into "dropCollection" ] else [] in
  let may_rename () = List.for_all (is_met ask) (On_database { db; action = "renameCollectionSameDB" } :: over) in
  if db = into_db && is_usual name && is_usual into && may_rename () && (sees name || not (sees into)) then []
  else
    [ at db name "find"; at db name "dropCollection"; at into_db into "insert"; at into_db into "createIndex" ] @ over

let lists (ask : Ask.t) =
  let all = On_database { db = ask.db; action = "listCollections" } in
  if Fields.flag ask.cmd "nameOnly" && Fields.flag ask.cmd "authorizedCollections" then [ One_of [ all; Anything_in ask.db ] ] else [ all ]

let of_named action (ask : Ask.t) =
  match Fields.text ask.cmd ask.name with
  | Some ns -> let db, name = Collections.split "" ns in [ at db name action ]
  | None -> [ at ask.db "" action ]

let profiles (ask : Ask.t) =
  let changes = On_database { db = ask.db; action = "enableProfiler" } in
  [ (if Fields.number ask.cmd ask.name = Some (-1) then One_of [ changes; at ask.db "system.profile" "find" ] else changes) ]

(* all that was written there, whatever it is *)
let written (ask : Ask.t) =
  let hidden = if ask.db = Accounts.home then [ at ask.db Accounts.users "find"; at ask.db Accounts.roles "find" ] else [] in
  at ask.db "" "changeStream" :: at ask.db "" "find" :: hidden

(* ---- users and roles ---------------------------------------------------------------------------------------- *)

let database action db = On_database { db; action }
let of_roles action ask = List.map (fun (r : Role.t) -> database action r.db) (Users.roles_named ask)

let of_privileges action (ask : Ask.t) =
  let one (p : Privilege.t) =
    match p.resource with Collections { db; _ } | Buckets { db; _ } -> database action db | Cluster | Everything -> database action Accounts.home
  in
  List.map one (List.map Privilege.given (Fields.list ask.cmd "privileges"))

let there (ask : Ask.t) name action = if Fields.there ask.cmd name then [ action ] else []

let creates_user ask =
  List.map (database "createUser") [ ask.Ask.db ] @ of_roles "grantRole" ask
  @ there ask "authenticationRestrictions" (database "setAuthenticationRestriction" ask.db)

let changes_user (ask : Ask.t) =
  let name = Option.value ~default:"" (Fields.text ask.cmd ask.name) in
  let own = match ask.peer.account with Some a -> a.name = name && a.db = ask.db | None -> false in
  let or_own action own_action = if own then One_of [ database action ask.db; database own_action ask.db ] else database action ask.db in
  let password = there ask "pwd" (or_own "changePassword" "changeOwnPassword") @ there ask "mechanisms" (or_own "changePassword" "changeOwnPassword") in
  let roles = if Fields.there ask.cmd "roles" then database "revokeRole" "" :: of_roles "grantRole" ask else [] in
  password @ roles
  @ there ask "customData" (or_own "changeCustomData" "changeOwnCustomData")
  @ there ask "authenticationRestrictions" (database "setAuthenticationRestriction" ask.db)

let sees_users ask =
  match Users.asked_for ask with
  | Users.Everybody -> [ On_cluster "viewUser" ]
  | All_here -> [ database "viewUser" ask.db ]
  | These names ->
    let others = List.filter (fun (name, db) -> match ask.peer.account with Some a -> a.name <> name || a.db <> db | None -> true) names in
    List.map (fun (_, db) -> database "viewUser" db) others

let sees_roles ask =
  let had = match ask.Ask.peer.account with Some a -> a.inherited | None -> [] in
  match Roles.asked_for ask with
  | None -> [ database "viewRole" ask.db ]
  | Some roles -> List.filter_map (fun (r : Role.t) -> if List.mem r had then None else Some (database "viewRole" r.db)) roles

let merges_users (ask : Ask.t) =
  let read name = match Fields.text ask.cmd name with Some ns when ns <> "" -> let db, name = Collections.split "" ns in [ at db name "find" ] | _ -> [] in
  read "tempUsersCollection" @ read "tempRolesCollection"
  @ List.map (fun action -> database action "") [ "createUser"; "dropUser"; "createRole"; "dropRole"; "grantRole"; "revokeRole" ]

(* ---- the rules -------------------------------------------------------------------------------------------------- *)

let rules : (string * rule) list =
  let several = List.map in
  several (fun name -> (name, Free)) [ "hello"; "ping"; "buildInfo"; "connectionStatus"; "listCommands"; "endSessions" ]
  @ several
      (fun name -> (name, Logged_in))
      (* the cursors, sessions and operations of others are not found *)
      [ "getMore"; "killCursors"; "startSession"; "refreshSessions"; "killSessions"; "commitTransaction"; "abortTransaction"; "whatsmyuri"; "listDatabases";
        "features";
        "configureFailPoint";
        (* and for each entry of a log it is seen what that needs *)
        "applyOps" ]
  @ several
      (fun name -> (name, on_cluster name))
      [ "serverStatus"; "hostInfo"; "getParameter"; "setParameter"; "getCmdLineOpts"; "getLog"; "logRotate"; "shutdown"; "top"; "connPoolStats"; "fsync";
        "getDefaultRWConcern"; "setDefaultRWConcern"; "replSetGetStatus"; "replSetGetConfig"; "invalidateUserCache"; "setFeatureCompatibilityVersion";
        "replSetResizeOplog"; "shardingState"; "getShardMap"; "flushRouterConfig" ]
  @ several
      (fun name -> (name, on_collection name))
      [ "collStats"; "validate"; "compact"; "listIndexes"; "convertToCapped"; "reIndex"; "createSearchIndexes"; "updateSearchIndex"; "dropSearchIndex";
        "listSearchIndexes" ]
  @ several (fun name -> (name, on_database name)) [ "dropDatabase"; "dbStats"; "dbHash" ]
  @ [ ("find", on_collection "find"); ("count", on_collection "find"); ("distinct", on_collection "find"); ("aggregate", Needs pipeline);
      ("mapReduce", Needs (fun ask -> pipeline { (Map_reduce.as_aggregate ask) with name = "aggregate" }));
      ("dataSize", Needs (of_named "find")); ("filemd5", Needs (fun ask -> [ at ask.db (File_hash.chunks ask) "find" ]));
      ("insert", Needs (fun ask -> own ask "insert" :: without_checking ask)); ("update", Needs updates); ("delete", on_collection "remove");
      ("findAndModify", Needs changes_one); ("bulkWrite", Needs bulk);
      ("create", Needs creates); ("collMod", Needs changes); ("cloneCollectionAsCapped", Needs copies); ("drop", on_collection "dropCollection");
      ("renameCollection", Needs renames);
      ("listCollections", Needs lists);
      ("createIndexes", on_collection "createIndex"); ("dropIndexes", on_collection "dropIndex"); ("planCacheClear", on_collection "planCacheWrite");
      ("profile", Needs profiles); ("burrowOplog", Needs written);
      ("fsyncUnlock", on_cluster "unlock"); ("lockInfo", on_cluster "serverStatus"); ("planCacheListFilters", on_collection "planCacheIndexFilter");
      ("getDiagnosticData", Needs (fun _ -> [ On_cluster "serverStatus"; On_cluster "replSetGetStatus" ]));
      ("killAllSessions", on_cluster "killAnySession"); ("killAllSessionsByPattern", on_cluster "killAnySession");
      ("currentOp", Needs (fun ask -> if Fields.flag ask.cmd "$ownOps" && ask.peer.account <> None then [] else [ On_cluster "inprog" ]));
      ("killOp", Needs (fun ask -> if Operations.is_own ask then [] else [ On_cluster "killop" ]));
      ("replSetInitiate", on_cluster "replSetConfigure"); ("replSetReconfig", on_cluster "replSetConfigure");
      ("replSetStepDown", on_cluster "replSetStateChange");
      ("replSetFreeze", on_cluster "replSetStateChange"); ("replSetMaintenance", on_cluster "replSetStateChange");
      ("replSetSyncFrom", on_cluster "replSetStateChange"); ("replSetGetRBID", on_cluster "internal");
      ("createUser", Needs creates_user); ("updateUser", Needs changes_user); ("dropUser", on_database "dropUser");
      ("dropAllUsersFromDatabase", on_database "dropUser");
      ("grantRolesToUser", Needs (of_roles "grantRole")); ("revokeRolesFromUser", Needs (of_roles "revokeRole")); ("usersInfo", Needs sees_users);
      ("createRole", Needs (fun ask -> (database "createRole" ask.db :: of_roles "grantRole" ask) @ of_privileges "grantRole" ask));
      ("updateRole", Needs (fun ask -> (database "revokeRole" "" :: of_roles "grantRole" ask) @ of_privileges "grantRole" ask));
      ("dropRole", on_database "dropRole"); ("dropAllRolesFromDatabase", on_database "dropRole"); ("grantRolesToRole", Needs (of_roles "grantRole"));
      ("revokeRolesFromRole", Needs (of_roles "revokeRole")); ("grantPrivilegesToRole", Needs (of_privileges "grantRole"));
      ("revokePrivilegesFromRole", Needs (of_privileges "revokeRole")); ("rolesInfo", Needs sees_roles); ("_mergeAuthzCollections", Needs merges_users) ]

let table = Named.of_list rules
let find name = Named.find_opt table name

(* ---- letting them in ----------------------------------------------------------------------------------------------- *)

exception Denied

let needs ask ~name =
  match find name with
  | Some (Needs needs) -> needs ask
  | Some (Free | Logged_in) -> []
  | None -> raise Denied

(* What it explains, by the name that this has in the table. That it cannot explain something it says itself. *)
let explains (ask : Ask.t) =
  let cmd = Fields.object_ ask.cmd ask.name in
  let inner = match cmd with Bson.Document ((name, _) :: _) -> name | _ -> "" in
  let name = if inner = "findandmodify" then "findAndModify" else inner in
  if find name = None then [] else needs { ask with cmd; name = inner } ~name

let check_login server peer ~name =
  if (not (is_free server)) && find name <> Some Free && rights server peer = None then Refused.refuse 13 "Command %s requires authentication" name

let check (ask : Ask.t) ~name =
  if not (is_free ask.server) then
    let needs = if name = "explain" then explains ask else needs ask ~name in
    if not (List.for_all (is_met ask) needs) then raise Denied
