open Burrow

(* ---- the time of a replica set ------------------------------------------------------------------------- *)

let latest (server : Server.t) =
  List.fold_left
    (fun last db -> match Databases.find server.databases db with Some e -> max last (Engine.oplog_lsn e) | None -> last)
    0L (Databases.names server.databases)

let timestamp lsn : Bson.t = Timestamp { t = Int64.to_int (Int64.shift_right_logical lsn 32); i = Int64.to_int (Int64.logand lsn 0xFFFFFFFFL) }

(* Drivers send it back with their next command, so that all members of a set agree on it. Here there is one. *)
let unsigned = Bson.doc [ ("hash", Binary { subtype = 0; data = String.make 20 '\000' }); ("keyId", Int64 0L) ]

let times (server : Server.t) =
  match server.replica_set with
  | None -> []
  | Some _ ->
    let time = timestamp (latest server) in
    Answer.values [ ("$clusterTime", Bson.doc [ ("clusterTime", time); ("signature", unsigned) ]); ("operationTime", time) ]

(* ---- hello ------------------------------------------------------------------------------------------------ *)

let member (ask : Ask.t) (set : Replica_set.t) =
  let me = Bson.str (Replica_set.host set ~reached:(Lazy.force ask.peer.reached)) in
  let last = Bson.doc [ ("ts", timestamp (latest ask.server)); ("t", Int64 (Int64.of_int Replica_set.term)) ] in
  let at = Bson.Date (Int64.of_float (set.began *. 1000.)) in
  ( [ ("hosts", Bson.Array [ me ]); ("setName", String set.name); ("setVersion", Int 1) ],
    [ ("secondary", Bson.Bool false); ("primary", me); ("me", me); ("electionId", set.election);
      ("lastWrite", Bson.doc [ ("opTime", last); ("lastWriteDate", at); ("majorityOpTime", last); ("majorityWriteDate", at) ]) ] )

let fields =
  Fields.[ ("helloOk", Flag); ("client", Object); ("compression", Any); ("saslSupportedMechs", Any); ("speculativeAuthenticate", Object); ("loadBalanced", Flag);
           ("topologyVersion", Any); ("maxAwaitTimeMS", Any); ("hostInfo", Any); ("backpressure", Any) ]

let run (ask : Ask.t) =
  let old = match ask.cmd with Document (("hello", _) :: _) -> false | _ -> true in
  let before, after = match ask.server.replica_set with Some set -> member ask set | None -> ([], []) in
  Option.iter (Peer.says ask.peer) (Bson.get ask.cmd "client");
  Answer.values
    ((if Fields.flag ask.cmd "helloOk" then [ ("helloOk", Bson.Bool true) ] else [])
    @ before
    @ [ ((if old then "ismaster" else "isWritablePrimary"), Bson.Bool true) ]
    @ after
    @ [ ("maxBsonObjectSize", Int Status.largest_document); ("maxMessageSizeBytes", Int ask.server.max_message_bytes);
        ("maxWriteBatchSize", Int Status.largest_batch); ("localTime", Answer.now ()); ("logicalSessionTimeoutMinutes", Int (int_of_float Session.lifetime / 60));
        ("connectionId", Int ask.peer.number); ("minWireVersion", Int 0); ("maxWireVersion", Int Status.wire_version);
        ("readOnly", Bool ask.server.read_only) ])

(* ---- the member of a set of one ------------------------------------------------------------------------------ *)

let set (ask : Ask.t) = match ask.server.replica_set with Some set -> set | None -> Query.Refused.refuse 76 "not running with --replSet"

let status ask =
  let s = set ask in
  let time = Bson.doc [ ("ts", timestamp (latest ask.server)); ("t", Int64 (Int64.of_int Replica_set.term)) ] and now = Answer.now () in
  let up = Bson.Int (int_of_float (Unix.gettimeofday () -. s.began)) in
  let me = Bson.str (Replica_set.host s ~reached:(Lazy.force ask.peer.reached)) in
  Answer.values
    [ ("set", String s.name); ("date", now); ("myState", Int 1); ("term", Int64 (Int64.of_int Replica_set.term)); ("syncSourceHost", String "");
      ("syncSourceId", Int (-1)); ("heartbeatIntervalMillis", Int64 2000L); ("majorityVoteCount", Int 1); ("writeMajorityCount", Int 1);
      ("votingMembersCount", Int 1); ("writableVotingMembersCount", Int 1);
      ("optimes", Bson.doc [ ("lastCommittedOpTime", time); ("lastCommittedWallTime", now); ("readConcernMajorityOpTime", time); ("appliedOpTime", time);
                             ("durableOpTime", time); ("lastAppliedWallTime", now); ("lastDurableWallTime", now) ]);
      ("members",
       Array [ Bson.doc [ ("_id", Int 0); ("name", me); ("health", Float 1.); ("state", Int 1); ("stateStr", String "PRIMARY"); ("uptime", up); ("optime", time);
                          ("optimeDate", now); ("syncSourceHost", String ""); ("syncSourceId", Int (-1)); ("infoMessage", String ""); ("configVersion", Int 1);
                          ("configTerm", Int Replica_set.term); ("self", Bool true); ("lastHeartbeatMessage", String "") ] ]) ]

let config ask =
  let s = set ask in
  let me = Bson.str (Replica_set.host s ~reached:(Lazy.force ask.peer.reached)) in
  let member =
    Bson.doc
      [ ("_id", Int 0); ("host", me); ("arbiterOnly", Bool false); ("buildIndexes", Bool true); ("hidden", Bool false); ("priority", Int 1); ("tags", Bson.doc []);
        ("secondaryDelaySecs", Int64 0L); ("votes", Int 1) ]
  in
  Answer.values
    [ ("config",
       Bson.doc [ ("_id", String s.name); ("version", Int 1); ("term", Int Replica_set.term); ("members", Array [ member ]); ("protocolVersion", Int64 1L);
                  ("writeConcernMajorityJournalDefault", Bool true);
                  ("settings", Bson.doc [ ("chainingAllowed", Bool true); ("heartbeatIntervalMillis", Int 2000); ("electionTimeoutMillis", Int 10000); ("replicaSetId", s.id) ]) ]) ]

(* It is one from the start, and does not become another. *)
let initiate ask = ignore (set ask); Query.Refused.refuse 23 "already initialized"
let step_down ask = ignore (set ask); Query.Refused.refuse 10107 "there is no other member that could become the primary"
let rollback_id ask = ignore (set ask); Answer.values [ ("rbid", Int 1) ]
