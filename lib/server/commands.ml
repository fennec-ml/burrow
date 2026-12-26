open Burrow

type kind = Reads | Writes | Perhaps_writes of (Ask.t -> bool)
type transaction = Inside | Ends | Outside of string

type t = {
  name : string;
  also : string list;
  kind : kind;
  about : Ask.t -> string list;
  admin : bool;
  levels : Concerns.levels;
  transaction : transaction;
  retryable : bool;
  counts : Counts.kind option;
  fields : Fields.t;
  run : Ask.t -> Answer.t;
}

let its_database (ask : Ask.t) = [ ask.db ]

(* of a cursor or a transaction, whatever database it is asked in *)
let none _ = []
let outside name = Outside (Printf.sprintf "Cannot run '%s' in a multi-document transaction." name)

let command ?(also = []) ?(about = its_database) ?(admin = false) ?(levels = Concerns.Only_local) ?transaction ?(retryable = false) ?(counts = Some Counts.Command)
    ?(needed = []) ?(others = false) ?(meant = false) name kind fields run =
  let transaction = Option.value ~default:(outside name) transaction in
  let fields, run = if meant then (Meant.field :: fields, Meant.first run) else (fields, run) in
  { name; also; kind; about; admin; levels; transaction; retryable; counts; fields = Fields.make ~needed ~others (Options.fields @ fields); run }

let nothing _ = []

(* ---- for a copy of a database that follows it --------------------------------------------------------------- *)

let log_fields = Fields.[ ("after", Number); ("limit", Number) ]

let log (ask : Ask.t) : Answer.t =
  let e = Ask.engine ask and number name = Fields.number ask.cmd name in
  if Engine.log e = None then Query.Refused.refuse 76 "the database '%s' keeps no log" ask.db;
  let last = Engine.oplog_saved e ~least:(Engine.oplog_last e) in
  match Engine.oplog_read e ~after:(Option.value ~default:0 (number "after")) ~upto:last ~bytes:Batches.most_bytes (Option.value ~default:1000 (number "limit")) with
  | Some (entries, _) -> [ ("entries", Raws (List.map Oplog.encode entries)); Answer.value "last" (Bson.int last.lsn) ]
  | None -> Query.Refused.refuse 286 "the log does not go back so far any more: its first entry is number %d" (Engine.oplog_first e)

(* ---- the table --------------------------------------------------------------------------------------------------- *)

let count_in_transaction =
  "Cannot run 'count' in a multi-document transaction. Please see http://dochub.mongodb.org/core/transaction-count for a recommended alternative."

let without_meaning_there = Outside "This command is not supported in transactions"

let reading =
  [ command "find" Reads ~meant:true ~levels:All ~transaction:Inside ~counts:(Some Query) Reading.find_fields Reading.find;
    command "count" Reads ~levels:All_but_snapshot ~transaction:(Outside count_in_transaction) Reading.count_fields Reading.count;
    command "distinct" Reads ~levels:All ~transaction:Inside ~needed:[ "key" ] Reading.distinct_fields Reading.distinct;
    command "aggregate" (Perhaps_writes Pipelines.writes) ~about:Pipelines.databases ~levels:All ~transaction:Inside ~counts:(Some Query) Pipelines.fields
      (Pipelines.aggregate ~explain:Explaining.pipeline);
    command "mapReduce" ~also:[ "mapreduce" ] (Perhaps_writes Map_reduce.writes) ~about:Map_reduce.databases ~needed:[ "map"; "reduce"; "out" ]
      Map_reduce.fields Map_reduce.run;
    command "getMore" Reads ~about:none ~levels:All ~transaction:Inside ~counts:(Some Getmore) ~needed:[ "collection" ] Batches.more Batches.get_more;
    command "killCursors" Reads ~about:none ~transaction:Inside ~needed:[ "cursors" ] Batches.kill Batches.kill_cursors ]

let writing =
  [ command "insert" Writes ~transaction:Inside ~retryable:true ~counts:None ~needed:[ "documents" ] Writing.insert_fields Writing.insert_all;
    command "update" Writes ~transaction:Inside ~retryable:true ~counts:None ~needed:[ "updates" ] Writing.update_fields Writing.update_all;
    command "delete" Writes ~transaction:Inside ~retryable:true ~counts:None ~needed:[ "deletes" ] Writing.delete_fields Writing.delete_all;
    command "findAndModify" ~also:[ "findandmodify" ] Writes ~transaction:Inside ~retryable:true Writing.find_and_modify_fields Writing.find_and_modify;
    command "bulkWrite" Writes ~admin:true ~about:Bulk.databases ~transaction:Inside ~retryable:true ~counts:None ~needed:[ "ops"; "nsInfo" ] Bulk.fields Bulk.run ]

let collections =
  [ command "create" Writes ~transaction:Inside Creating.fields Creating.create;
    command "collMod" Writes ~meant:true Altering.fields Altering.change;
    command "convertToCapped" Writes Altering.cap_fields Altering.cap;
    command "cloneCollectionAsCapped" Writes Altering.copy_fields Altering.copy;
    command "drop" Writes ~meant:true [] Collections.drop;
    command "dropDatabase" Writes Collections.drop_database_fields Collections.drop_database;
    command "renameCollection" Writes ~admin:true ~about:(fun ask -> [ fst (Collections.renamed ask) ]) ~needed:[ "to" ] Collections.rename_fields Collections.rename;
    command "listCollections" Reads Collections.list_fields Collections.list;
    command "listDatabases" Reads ~admin:true Collections.databases_fields Collections.databases;
    command "createIndexes" Writes ~meant:true ~transaction:Inside ~needed:[ "indexes" ] Indexes.create_fields Indexes.create;
    command "listIndexes" Reads Indexes.list_fields Indexes.list;
    command "dropIndexes" ~also:[ "deleteIndexes" ] Writes ~meant:true ~needed:[ "index" ] Indexes.drop_fields Indexes.drop;
    command "createSearchIndexes" Reads ~others:true [] Indexes.search;
    command "updateSearchIndex" Reads ~others:true [] Indexes.search;
    command "dropSearchIndex" Reads ~others:true [] Indexes.search;
    command "listSearchIndexes" Reads ~others:true [] Indexes.search;
    command "collStats" ~also:[ "collstats" ] Reads Sizes.collection_fields Sizes.collection;
    command "dbStats" ~also:[ "dbstats" ] Reads Sizes.database_fields Sizes.database;
    command "dataSize" ~also:[ "datasize" ] Reads Weight.fields Weight.run;
    command "dbHash" ~also:[ "dbhash" ] Reads ~others:true [] Fingerprint.run;
    command "filemd5" Reads ~others:true [] File_hash.run;
    command "validate" (Perhaps_writes Care.repairs) ~others:true [] Care.validate;
    command "reIndex" Writes ~others:true [] Care.reindex;
    command "compact" Writes Care.compact_fields Care.compact;
    command "planCacheClear" Writes Care.plan_fields Care.forget_plans;
    command "fsync" Reads ~admin:true Care.sync_fields Care.sync;
    command "fsyncUnlock" Reads ~admin:true [] Care.unlock;
    command "applyOps" Writes ~about:Applying.databases [ ("applyOps", List); ("allowAtomic", Flag); ("bypassDocumentValidation", Truth) ] Applying.run ]

let sessions =
  let ends = Fields.[ ("recoveryToken", Any) ] in
  [ command "startSession" Reads ~transaction:without_meaning_there [] Sessions.start;
    command "endSessions" Reads ~transaction:without_meaning_there [ ("endSessions", Each (Part Sessions.id_fields)) ] Sessions.end_;
    command "refreshSessions" Reads [ ("refreshSessions", Each (Part Sessions.id_fields)) ] Sessions.refresh;
    command "killSessions" Reads [ ("killSessions", Each (Part Sessions.id_fields)) ] Sessions.kill;
    command "killAllSessions" Writes [ ("killAllSessions", Each (Part Sessions.user_fields)) ] Sessions.kill_users;
    command "killAllSessionsByPattern" Writes [ ("killAllSessionsByPattern", Each (Part Sessions.pattern_fields)) ] Sessions.kill_patterns;
    command "commitTransaction" Reads ~admin:true ~about:none ~transaction:Ends ends Sessions.commit;
    command "abortTransaction" Reads ~admin:true ~about:none ~transaction:Ends ends Sessions.abort ]

let status =
  [ command "hello" ~also:[ "isMaster"; "ismaster" ] Reads ~transaction:without_meaning_there Hello.fields Hello.run;
    command "ping" Reads ~transaction:without_meaning_there [] nothing;
    command "buildInfo" ~also:[ "buildinfo" ] Reads [] Status.build_info;
    command "whatsmyuri" Reads ~transaction:without_meaning_there [] (fun ask -> Answer.values [ ("you", String ask.peer.address) ]);
    command "connectionStatus" Reads ~transaction:without_meaning_there [ ("showPrivileges", Truth) ] Status.connection_status;
    command "hostInfo" Reads [] Machine.host_info;
    command "top" Reads ~admin:true [] Status.top;
    command "setFeatureCompatibilityVersion" Reads ~admin:true [ ("setFeatureCompatibilityVersion", Text); ("confirm", Flag) ] Status.set_compatibility;
    command "getParameter" Reads ~admin:true ~others:true [] Parameters.get;
    command "setParameter" Reads ~admin:true ~others:true [] Parameters.set;
    command "configureFailPoint" Reads ~admin:true ~others:true [] Status.fail_point;
    command "getCmdLineOpts" Reads ~admin:true [] Administration.command_line;
    command "getLog" Reads ~admin:true Administration.log_fields Administration.log;
    command "logRotate" Reads ~admin:true [] Administration.rotate;
    command "shutdown" Reads ~admin:true Administration.shutdown_fields Administration.shutdown;
    command "profile" (Perhaps_writes Profiler.sets_level) Profiler.fields Profiler.run;
    command "getDefaultRWConcern" Reads ~admin:true [ ("inMemory", Flag) ] Member.show_defaults;
    command "setDefaultRWConcern" Writes ~admin:true Member.default_fields Member.set_defaults;
    command "currentOp" Reads ~admin:true ~others:true [] Operations.current;
    command "killOp" Reads ~admin:true ~others:true [] Operations.kill;
    command "burrowOplog" Reads log_fields log ]

let absent =
  [ command "features" Reads ~others:true [] Absent.features;
    command "connPoolStats" Reads ~others:true [] Absent.connections;
    command "lockInfo" Reads ~admin:true ~others:true [] Absent.locks;
    command "planCacheListFilters" Reads ~others:true [] Absent.filters;
    command "shardingState" Reads ~admin:true ~others:true [] Absent.shards;
    command "getShardMap" Reads ~admin:true ~others:true [] Absent.no_shards;
    command "flushRouterConfig" Reads ~admin:true ~others:true [] Absent.no_shards ]

let replica_set =
  let still_primary = Member.as_primary "primaries can't modify maintenance mode" and no_source = Member.as_primary "primaries don't sync" in
  let frozen = Member.as_primary "Cannot freeze node when primary or running for election, state: Primary" in
  [ command "replSetGetStatus" Reads ~admin:true [ ("initialSync", Any) ] Member.status;
    command "replSetGetConfig" Reads ~admin:true ~others:true [ ("commitmentStatus", Flag) ] Member.config;
    command "replSetInitiate" Reads ~admin:true [] Member.initiate;
    command "replSetReconfig" Reads ~admin:true [ ("force", Flag) ] Member.configure;
    command "replSetStepDown" Reads ~admin:true Member.step_down_fields Member.step_down;
    command "replSetFreeze" Reads ~admin:true [] frozen;
    command "replSetMaintenance" Reads ~admin:true [] still_primary;
    command "replSetSyncFrom" Reads ~admin:true [] no_source;
    command "replSetGetRBID" Reads ~admin:true [] Member.rollback_id;
    command "replSetResizeOplog" Writes ~admin:true Member.resize_fields Member.resize_log ]

let users =
  let some_roles name = [ (name, Fields.Text); ("roles", List) ] and some_privileges name = Fields.[ (name, Text); ("privileges", Each (Part Privilege.fields)) ] in
  [ command "createUser" Writes ~needed:[ "roles" ] Users.create_fields Users.create;
    command "updateUser" Writes Users.update_fields Users.update;
    command "dropUser" Writes [ ("dropUser", Text) ] Users.drop;
    command "dropAllUsersFromDatabase" Writes [] Users.drop_all;
    command "grantRolesToUser" Writes ~needed:[ "roles" ] (some_roles "grantRolesToUser") Users.grant;
    command "revokeRolesFromUser" Writes ~needed:[ "roles" ] (some_roles "revokeRolesFromUser") Users.revoke;
    command "usersInfo" Reads Users.info_fields Users.info;
    command "createRole" Writes ~needed:[ "privileges"; "roles" ] Roles.create_fields Roles.create;
    command "updateRole" Writes Roles.update_fields Roles.update;
    command "dropRole" Writes [ ("dropRole", Text) ] Roles.drop;
    command "dropAllRolesFromDatabase" Writes [] Roles.drop_all;
    command "grantRolesToRole" Writes ~needed:[ "roles" ] (some_roles "grantRolesToRole") Roles.grant_roles;
    command "revokeRolesFromRole" Writes ~needed:[ "roles" ] (some_roles "revokeRolesFromRole") Roles.revoke_roles;
    command "grantPrivilegesToRole" Writes ~needed:[ "privileges" ] (some_privileges "grantPrivilegesToRole") Roles.grant_privileges;
    command "revokePrivilegesFromRole" Writes ~needed:[ "privileges" ] (some_privileges "revokePrivilegesFromRole") Roles.revoke_privileges;
    command "rolesInfo" Reads Roles.info_fields Roles.info;
    command "_mergeAuthzCollections" Writes ~admin:true Merging.fields Merging.run;
    command "invalidateUserCache" Reads ~admin:true [] (fun ask -> Accounts.all_changed ask.server.accounts; []) ]

let by_name a b = String.compare a.name b.name

(* the commands of MongoDB's stable interface, as far as Burrow has them *)
let stable =
  [ "abortTransaction"; "aggregate"; "bulkWrite"; "collMod"; "commitTransaction"; "count"; "create"; "createIndexes"; "delete"; "drop"; "dropDatabase"; "dropIndexes";
    "endSessions"; "explain"; "find"; "findAndModify"; "getMore"; "hello"; "insert"; "killCursors"; "listCollections"; "listDatabases"; "listIndexes"; "ping";
    "refreshSessions"; "update" ]

let described c =
  let needs_login = match List.assoc_opt c.name Access.rules with Some Free -> false | _ -> true in
  let reads = match c.kind with Writes -> false | Reads | Perhaps_writes _ -> true in
  let versions = Bson.Array (if List.mem c.name stable then [ String "1" ] else []) in
  ( c.name,
    Bson.doc
      [ ("help", String ""); ("requiresAuth", Bool needs_login); ("requiresAuthzChecks", Bool needs_login); ("secondaryOk", Bool reads);
        ("adminOnly", Bool c.admin); ("apiVersions", versions); ("deprecatedApiVersions", Array []) ] )

let known =
  let named c = List.map (fun name -> (name, c)) (c.name :: c.also) in
  let table = Named.of_list (List.concat_map (List.concat_map named) [ reading; writing; collections; sessions; status; absent; replica_set; users ]) in
  let fields_of name = Option.map (fun c -> c.fields) (Named.find_opt table name) in
  let all () = List.sort_uniq by_name (List.of_seq (Named.to_seq_values table)) in
  let listed _ = Answer.values [ ("commands", Document (List.map described (all ()))) ] in
  let commands () = List.sort String.compare (Login.commands @ List.map (fun c -> c.name) (all ())) in
  let add c = Named.replace table c.name c in
  add (command "listCommands" Reads [] listed);
  add (command "explain" Reads ~levels:All Explaining.fields (Explaining.run ~fields_of));
  add (command "serverStatus" Reads ~others:true [] (Server_status.run ~commands));
  add (command "getDiagnosticData" Reads ~admin:true [] (Server_status.diagnostic ~commands));
  table

let find name = Named.find_opt known name
let all () = List.sort_uniq by_name (List.of_seq (Named.to_seq_values known))

let%test_unit "every command says who may give it" =
  let without = List.filter (fun (c : t) -> c.name <> "explain" && not (List.mem_assoc c.name Access.rules)) (all ()) in
  Hunt_unit.check_eq "none is without a rule" ~show:(String.concat " ") ~expected:[] ~got:(List.map (fun (c : t) -> c.name) without)
