open Burrow
open Query

let set (ask : Ask.t) = match ask.server.replica_set with Some set -> set | None -> Refused.refuse 76 "not running with --replSet"
let me (ask : Ask.t) s = Bson.str (Replica_set.host s ~reached:(Lazy.force ask.peer.reached))

let begun ask =
  let s = set ask in
  match s.configuration with Some c -> (s, c) | None -> Refused.refuse 94 "no replset config has been received"

let state ask =
  let s, c = begun ask in
  let time = Bson.doc [ ("ts", Answer.time (Clock.now ())); ("t", Int64 (Int64.of_int Replica_set.term)) ] and now = Answer.now () in
  let up = Bson.Int (int_of_float (Unix.gettimeofday () -. s.began)) in
  let member =
    Bson.doc
      [ ("_id", Int 0); ("name", me ask s); ("health", Float 1.); ("state", Int 1); ("stateStr", String "PRIMARY"); ("uptime", up); ("optime", time);
        ("optimeDate", now); ("syncSourceHost", String ""); ("syncSourceId", Int (-1)); ("infoMessage", String ""); ("configVersion", Int (Configuration.version c));
        ("configTerm", Int Replica_set.term); ("self", Bool true); ("lastHeartbeatMessage", String "") ]
  in
  [ ("set", Bson.String s.name); ("date", now); ("myState", Int 1); ("term", Int64 (Int64.of_int Replica_set.term)); ("syncSourceHost", String "");
    ("syncSourceId", Int (-1)); ("heartbeatIntervalMillis", Int64 2000L); ("majorityVoteCount", Int 1); ("writeMajorityCount", Int 1);
    ("votingMembersCount", Int 1); ("writableVotingMembersCount", Int 1);
    ("optimes", Bson.doc [ ("lastCommittedOpTime", time); ("lastCommittedWallTime", now); ("readConcernMajorityOpTime", time); ("appliedOpTime", time);
                           ("durableOpTime", time); ("lastAppliedWallTime", now); ("lastDurableWallTime", now) ]);
    ("members", Array [ member ]) ]

let status ask = Answer.values (state ask)

let config ask =
  let _, c = begun ask in
  Answer.values [ ("config", Configuration.shown c ~reached:(Lazy.force ask.peer.reached)) ]

(* ---- what it is to be ------------------------------------------------------------------------------------ *)

let configurations = ("local", "system.replset")
let defaults = ("config", "settings")

let resume (server : Server.t) =
  let resume_set (s : Replica_set.t) =
    if s.configuration = None then s.configuration <- Option.bind (Kept.find server configurations (Bson.doc [])) (Configuration.kept ~name:s.name);
    Option.iter (fun doc -> server.defaults <- Defaults.of_document doc) (Kept.find server defaults Defaults.id)
  in
  Option.iter resume_set server.replica_set

let becomes (ask : Ask.t) (s : Replica_set.t) c =
  Kept.write ask.server configurations ~instead_of:(Bson.doc []) (Configuration.document c);
  let first = s.configuration = None in
  s.configuration <- Some c;
  Peer.tell ask.peer (Configured { first; configuration = Configuration.shown c ~reached:(Lazy.force ask.peer.reached) })

(* Without a configuration, or with none in what is given, it is the usual one, and each client is told the address that it came by. *)
let initiate (ask : Ask.t) =
  match ask.server.replica_set with
  | None -> Refused.refuse 76 "This node was not started with replication enabled."
  | Some { configuration = Some _; _ } -> Refused.refuse 23 "already initialized"
  | Some s -> (
    match Bson.get ask.cmd ask.name with
    | Some (Document (_ :: _) as wanted) -> becomes ask s (Configuration.read ~name:s.name wanted); []
    | _ ->
      becomes ask s (Configuration.usual s.name);
      Answer.values [ ("info2", String "no configuration specified. Using a default configuration for the set"); ("me", me ask s) ])

let configure (ask : Ask.t) =
  let s, was = begun ask in
  match Bson.get ask.cmd ask.name with
  | Some (Document _ as wanted) -> becomes ask s (Configuration.read ~name:s.name ~was ~force:(Fields.flag ask.cmd "force") wanted); []
  | _ -> Refused.refuse 2 "no configuration specified"

(* ---- what counts for who says nothing ------------------------------------------------------------------------- *)

let in_a_set (ask : Ask.t) = if ask.server.replica_set = None then Refused.refuse 51300 "'%s' is not supported on standalone nodes." ask.name

let show_defaults (ask : Ask.t) =
  in_a_set ask;
  let in_memory = if Fields.flag ask.cmd "inMemory" then [ ("inMemory", Bson.Bool true) ] else [] in
  Answer.values (Defaults.shown ask.server.defaults @ in_memory @ [ ("localUpdateWallClockTime", Answer.now ()) ])

let default_fields = Fields.[ ("defaultReadConcern", Object); ("defaultWriteConcern", Object) ]

let set_defaults (ask : Ask.t) =
  in_a_set ask;
  let given = Fields.object_opt ask.cmd and server = ask.server in
  let write = given "defaultWriteConcern" and read = given "defaultReadConcern" in
  if write = None && read = None then
    Refused.refuse 2 "At least one of the \"defaultReadConcern\" or \"defaultWriteConcern\" fields must be present";
  let changed = Defaults.change server.defaults ~write ~read ~at:(Answer.time (Clock.now ())) in
  Option.iter (Kept.write server defaults ~instead_of:Defaults.id) (Defaults.document changed);
  server.defaults <- changed;
  show_defaults ask

(* ---- how far the log goes back ------------------------------------------------------------------------------- *)

let resize_fields = Fields.[ ("size", Number); ("minRetentionHours", Number) ]

let resize_log (ask : Ask.t) =
  match Databases.logs ask.server.databases with
  | None -> Refused.refuse 26 "oplog does not exist"
  | Some reach ->
    let between name least most =
      let check v =
        if v < least then Refused.refuse 2 "BSON field '%s' value must be >= %g, actual value '%g'" name least v;
        if v > most then Refused.refuse 2 "BSON field '%s' value must be <= %g, actual value '%g'" name most v
      in
      let given = Option.bind (Bson.get ask.cmd name) Bson.as_float in
      Option.iter check given;
      given
    in
    let megabytes = between "size" 990. 0x1p30 and hours = between "minRetentionHours" 0. infinity in
    Databases.keep_logs ask.server.databases ~reach:(Oplog.resized ?megabytes ?hours reach) ();
    []

(* ---- what only others could do ------------------------------------------------------------------------------- *)

let step_down_fields = Fields.[ ("secondaryCatchUpPeriodSecs", Number); ("force", Flag) ]

let step_down (ask : Ask.t) =
  ignore (set ask);
  let forced = Fields.flag ask.cmd "force" and seconds = Option.value ~default:60 (Option.bind (Bson.get ask.cmd ask.name) Fields.whole) in
  if seconds < 0 then Refused.refuse 2 "stepdown period must be a positive integer";
  if seconds < Option.value ~default:(if forced then 0 else 10) (Fields.number ask.cmd "secondaryCatchUpPeriodSecs") then
    Refused.refuse 2 "stepdown period must be longer than secondaryCatchUpPeriodSecs";
  if forced then Refused.refuse 72 "The only member of a replica set of Burrow is its primary at all times, and does not step down";
  Refused.refuse 262 "No electable secondaries caught up: this is the only member of its replica set"

let rollback_id ask = ignore (set ask); Answer.values [ ("rbid", Int 1) ]
let as_primary why ask = ignore (set ask); Refused.refuse 95 "%s" why
