open Burrow
open Query

let timestamp (t, i) = Bson.Timestamp { t; i }
let set (ask : Ask.t) = match ask.server.replica_set with Some set -> set | None -> Refused.refuse 76 "not running with --replSet"
let me (ask : Ask.t) s = Bson.str (Replica_set.host s ~reached:(Lazy.force ask.peer.reached))

let status ask =
  let s = set ask in
  let time = Bson.doc [ ("ts", timestamp (Clock.now ())); ("t", Int64 (Int64.of_int Replica_set.term)) ] and now = Answer.now () in
  let up = Bson.Int (int_of_float (Unix.gettimeofday () -. s.began)) in
  let member =
    Bson.doc
      [ ("_id", Int 0); ("name", me ask s); ("health", Float 1.); ("state", Int 1); ("stateStr", String "PRIMARY"); ("uptime", up); ("optime", time);
        ("optimeDate", now); ("syncSourceHost", String ""); ("syncSourceId", Int (-1)); ("infoMessage", String ""); ("configVersion", Int 1);
        ("configTerm", Int Replica_set.term); ("self", Bool true); ("lastHeartbeatMessage", String "") ]
  in
  Answer.values
    [ ("set", String s.name); ("date", now); ("myState", Int 1); ("term", Int64 (Int64.of_int Replica_set.term)); ("syncSourceHost", String "");
      ("syncSourceId", Int (-1)); ("heartbeatIntervalMillis", Int64 2000L); ("majorityVoteCount", Int 1); ("writeMajorityCount", Int 1);
      ("votingMembersCount", Int 1); ("writableVotingMembersCount", Int 1);
      ("optimes", Bson.doc [ ("lastCommittedOpTime", time); ("lastCommittedWallTime", now); ("readConcernMajorityOpTime", time); ("appliedOpTime", time);
                             ("durableOpTime", time); ("lastAppliedWallTime", now); ("lastDurableWallTime", now) ]);
      ("members", Array [ member ]) ]

let config ask =
  let s = set ask in
  let member =
    Bson.doc
      [ ("_id", Int 0); ("host", me ask s); ("arbiterOnly", Bool false); ("buildIndexes", Bool true); ("hidden", Bool false); ("priority", Int 1);
        ("tags", Bson.doc []); ("secondaryDelaySecs", Int64 0L); ("votes", Int 1) ]
  in
  let settings =
    Bson.doc
      [ ("chainingAllowed", Bool true); ("heartbeatIntervalMillis", Int 2000); ("heartbeatTimeoutSecs", Int 10); ("electionTimeoutMillis", Int 10000);
        ("catchUpTimeoutMillis", Int (-1)); ("catchUpTakeoverDelayMillis", Int 30000); ("getLastErrorModes", Bson.doc []);
        ("getLastErrorDefaults", Bson.doc [ ("w", Int 1); ("wtimeout", Int 0) ]); ("replicaSetId", s.id) ]
  in
  Answer.values
    [ ("config",
       Bson.doc [ ("_id", String s.name); ("version", Int 1); ("term", Int Replica_set.term); ("members", Array [ member ]); ("protocolVersion", Int64 1L);
                  ("writeConcernMajorityJournalDefault", Bool true); ("settings", settings) ]) ]

(* It is one from the start, and has one member, which tells each client the address that it came by. *)
let initiate (ask : Ask.t) =
  if ask.server.replica_set = None then Refused.refuse 76 "This node was not started with replication enabled.";
  Refused.refuse 23 "already initialized"

let configure (ask : Ask.t) =
  let s = set ask and wanted = Fields.object_ ask.cmd ask.name in
  if Fields.number wanted "version" = None then Refused.refuse 93 "BSON field 'ReplSetConfig.version' is missing but a required field";
  match Fields.text wanted "_id" with
  | Some name when name <> s.name ->
    Refused.refuse 93
      "Rejecting reconfig where new config set name differs from command line set name, new config set name: %s, old config set name: %s" name s.name
  | _ -> Refused.refuse 103 "Burrow is the only member of its replica set, and cannot get others"

let step_down_fields = Fields.[ ("secondaryCatchUpPeriodSecs", Number); ("force", Flag) ]

let step_down (ask : Ask.t) =
  ignore (set ask);
  let seconds = Option.bind (Bson.get ask.cmd ask.name) Fields.whole in
  if Option.value ~default:60 seconds <= Option.value ~default:10 (Fields.number ask.cmd "secondaryCatchUpPeriodSecs") then
    Refused.refuse 2 "stepdown period must be longer than secondaryCatchUpPeriodSecs";
  Refused.refuse 262 "No electable secondaries caught up: this is the only member of its replica set"

let rollback_id ask = ignore (set ask); Answer.values [ ("rbid", Int 1) ]
let as_primary why ask = ignore (set ask); Refused.refuse 95 "%s" why
