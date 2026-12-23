open Burrow

type access = Anyone | Of_reader | Of_writer | Of_either of (Ask.t -> bool)
type transaction = Inside | Ends | Outside of string

type t = {
  name : string;
  also : string list;
  access : access;
  about : Ask.t -> string list;
  admin : bool;
  reads : bool;
  transaction : transaction;
  retryable : bool;
  counts : Counts.kind option;
  fields : Fields.t;
  run : Ask.t -> Answer.t;
}

let its_database (ask : Ask.t) = [ ask.db ]
let outside name = Outside (Printf.sprintf "Cannot run '%s' in a multi-document transaction." name)

let command ?(also = []) ?(about = its_database) ?(admin = false) ?(reads = false) ?transaction ?(retryable = false) ?(counts = Some Counts.Command)
    ?(needed = []) ?(others = false) name access fields run =
  let transaction = Option.value ~default:(outside name) transaction in
  { name; also; access; about; admin; reads; transaction; retryable; counts; fields = Fields.make ~needed ~others (Options.fields @ fields); run }

let nothing _ = []

(* ---- for a copy of a database that follows it --------------------------------------------------------------- *)

let log_fields = Fields.[ ("fromLsn", Any); ("limit", Number) ]

let log (ask : Ask.t) : Answer.t =
  let e = Ask.engine ask in
  let from_lsn = Option.value ~default:0L (Fields.long ask.cmd "fromLsn") and limit = Option.value ~default:1000 (Fields.number ask.cmd "limit") in
  let entries = List.map (fun entry -> Codec.encode (Oplog.bson_of_entry entry)) (Engine.oplog_tail e ~from_lsn ~limit) in
  [ ("entries", Raws (fst (Batches.cut ~docs:limit entries))); Answer.value "floor" (Int64 (Engine.oplog_floor e)); Answer.value "last" (Int64 (Engine.oplog_lsn e)) ]

(* ---- the table --------------------------------------------------------------------------------------------------- *)

let count_in_transaction =
  "Cannot run 'count' in a multi-document transaction. Please see http://dochub.mongodb.org/core/transaction-count for a recommended alternative."

let without_meaning_there = Outside "This command is not supported in transactions"

let reading =
  [ command "find" Of_reader ~reads:true ~transaction:Inside ~counts:(Some Query) Reading.find_fields Reading.find;
    command "count" Of_reader ~reads:true ~transaction:(Outside count_in_transaction) Reading.count_fields Reading.count;
    command "distinct" Of_reader ~reads:true ~transaction:Inside ~needed:[ "key" ] Reading.distinct_fields Reading.distinct;
    command "aggregate" (Of_either Pipelines.writes) ~reads:true ~transaction:Inside Pipelines.fields Pipelines.aggregate;
    command "getMore" Anyone ~transaction:Inside ~counts:(Some Getmore) ~needed:[ "collection" ] Batches.more Batches.get_more;
    command "killCursors" Anyone ~transaction:Inside ~needed:[ "cursors" ] Batches.kill Batches.kill_cursors ]

let writing =
  [ command "insert" Of_writer ~transaction:Inside ~retryable:true ~counts:None ~needed:[ "documents" ] Writing.insert_fields Writing.insert_all;
    command "update" Of_writer ~transaction:Inside ~retryable:true ~counts:None ~needed:[ "updates" ] Writing.update_fields Writing.update_all;
    command "delete" Of_writer ~transaction:Inside ~retryable:true ~counts:None ~needed:[ "deletes" ] Writing.delete_fields Writing.delete_all;
    command "findAndModify" ~also:[ "findandmodify" ] Of_writer ~transaction:Inside ~retryable:true Writing.find_and_modify_fields Writing.find_and_modify;
    command "bulkWrite" Of_writer ~admin:true ~about:Bulk.databases ~transaction:Inside ~retryable:true ~counts:None ~needed:[ "ops"; "nsInfo" ] Bulk.fields Bulk.run ]

let collections =
  [ command "create" Of_writer ~transaction:Inside Collections.create_fields Collections.create;
    command "collMod" Of_writer Collections.change_fields Collections.change;
    command "drop" Of_writer [] Collections.drop;
    command "dropDatabase" Of_writer Collections.drop_database_fields Collections.drop_database;
    command "renameCollection" Of_writer ~admin:true ~about:(fun ask -> [ fst (Collections.renamed ask) ]) ~needed:[ "to" ] Collections.rename_fields Collections.rename;
    command "listCollections" Of_reader Collections.list_fields Collections.list;
    command "listDatabases" Anyone ~admin:true Collections.databases_fields Collections.databases;
    command "createIndexes" Of_writer ~transaction:Inside ~needed:[ "indexes" ] Indexes.create_fields Indexes.create;
    command "listIndexes" Of_reader Indexes.list_fields Indexes.list;
    command "dropIndexes" ~also:[ "deleteIndexes" ] Of_writer ~needed:[ "index" ] Indexes.drop_fields Indexes.drop;
    command "collStats" ~also:[ "collstats" ] Of_reader Sizes.collection_fields Sizes.collection;
    command "dbStats" ~also:[ "dbstats" ] Of_reader Sizes.database_fields Sizes.database;
    command "dataSize" ~also:[ "datasize" ] Of_reader Sizes.data_fields Sizes.data;
    command "validate" Of_writer Care.validate_fields Care.validate;
    command "compact" Of_writer Care.compact_fields Care.compact;
    command "planCacheClear" Of_writer Care.plan_fields nothing;
    command "fsync" Of_writer ~admin:true Care.sync_fields Care.sync ]

let sessions =
  let ends = Fields.[ ("recoveryToken", Any) ] and anywhere _ = [] in
  [ command "startSession" Anyone ~transaction:without_meaning_there [] Sessions.start;
    command "endSessions" Anyone ~transaction:without_meaning_there [ ("endSessions", Each Sessions.id_fields) ] Sessions.end_;
    command "refreshSessions" Anyone [ ("refreshSessions", Each Sessions.id_fields) ] Sessions.refresh;
    command "killSessions" Anyone [ ("killSessions", Each Sessions.id_fields) ] Sessions.kill;
    command "killAllSessions" Of_writer [ ("killAllSessions", Each Sessions.user_fields) ] Sessions.kill_users;
    command "killAllSessionsByPattern" Of_writer [ ("killAllSessionsByPattern", Each Sessions.pattern_fields) ] Sessions.kill_patterns;
    command "commitTransaction" Anyone ~admin:true ~about:anywhere ~transaction:Ends ends Sessions.commit;
    command "abortTransaction" Anyone ~admin:true ~about:anywhere ~transaction:Ends ends Sessions.abort ]

let status =
  [ command "hello" Anyone ~transaction:without_meaning_there Hello.fields Hello.run;
    command "isMaster" ~also:[ "ismaster" ] Anyone ~transaction:without_meaning_there Hello.fields Hello.run;
    command "ping" Anyone ~transaction:without_meaning_there [] nothing;
    command "buildInfo" ~also:[ "buildinfo" ] Anyone [] Status.build_info;
    command "whatsmyuri" Anyone ~transaction:without_meaning_there [] (fun ask -> Answer.values [ ("you", String ask.peer.address) ]);
    command "connectionStatus" Anyone ~transaction:without_meaning_there [ ("showPrivileges", Flag) ] Status.connection_status;
    command "serverStatus" Anyone ~others:true [] Status.server_status;
    command "hostInfo" Anyone ~admin:true [] Status.host_info;
    command "getParameter" Anyone ~admin:true ~others:true [] Status.get_parameter;
    command "setParameter" Of_writer ~admin:true ~others:true [] Status.set_parameter;
    command "configureFailPoint" Of_writer ~admin:true ~others:true [] Status.fail_point;
    command "getCmdLineOpts" Anyone ~admin:true [] Status.command_line;
    command "getLog" Anyone ~admin:true [] Status.log;
    command "profile" Of_reader Status.profile_fields Status.profile;
    command "getDefaultRWConcern" Anyone ~admin:true [ ("inMemory", Flag) ] Status.default_concerns;
    command "currentOp" Anyone ~admin:true ~others:true [] Operations.current;
    command "killOp" Anyone ~admin:true Operations.kill_fields Operations.kill;
    command "usersInfo" Anyone Users.info_fields Users.info;
    command "rolesInfo" Anyone Users.roles_fields Users.roles;
    command "burrowOplog" Of_reader log_fields log ]

let replica_set =
  [ command "replSetGetStatus" Anyone ~admin:true [ ("initialSync", Any) ] Hello.status;
    command "replSetGetConfig" Anyone ~admin:true [ ("commitmentStatus", Flag); ("includeNewlyAdded", Flag) ] Hello.config;
    command "replSetInitiate" Of_writer ~admin:true [] Hello.initiate;
    command "replSetStepDown" Of_writer ~admin:true [ ("secondaryCatchUpPeriodSecs", Any); ("force", Flag) ] Hello.step_down;
    command "replSetGetRBID" Anyone ~admin:true [] Hello.rollback_id ]

let known =
  let all = Hashtbl.create 128 in
  let enter c = List.iter (fun name -> Hashtbl.replace all name c) (c.name :: c.also) in
  List.iter (List.iter enter) [ reading; writing; collections; sessions; status; replica_set ];
  enter (command "explain" Of_reader Explaining.fields (Explaining.run ~fields_of:(fun name -> Option.map (fun c -> c.fields) (Hashtbl.find_opt all name))));
  all

let find name = Hashtbl.find_opt known name
