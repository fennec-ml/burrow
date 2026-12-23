open Burrow
open Query

let timestamp (t, i) = Bson.Timestamp { t; i }
let set (ask : Ask.t) = match ask.server.replica_set with Some set -> set | None -> Refused.refuse 76 "not running with --replSet"
let me (ask : Ask.t) s = Bson.str (Replica_set.host s ~reached:(Lazy.force ask.peer.reached))

let begun ask =
  let s = set ask in
  match s.configuration with Some c -> (s, c) | None -> Refused.refuse 94 "no replset config has been received"

let status ask =
  let s, c = begun ask in
  let time = Bson.doc [ ("ts", timestamp (Clock.now ())); ("t", Int64 (Int64.of_int Replica_set.term)) ] and now = Answer.now () in
  let up = Bson.Int (int_of_float (Unix.gettimeofday () -. s.began)) in
  let member =
    Bson.doc
      [ ("_id", Int 0); ("name", me ask s); ("health", Float 1.); ("state", Int 1); ("stateStr", String "PRIMARY"); ("uptime", up); ("optime", time);
        ("optimeDate", now); ("syncSourceHost", String ""); ("syncSourceId", Int (-1)); ("infoMessage", String ""); ("configVersion", Int (Configuration.version c));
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
  let _, c = begun ask in
  Answer.values [ ("config", Configuration.shown c ~reached:(Lazy.force ask.peer.reached)) ]

(* ---- what it is to be ------------------------------------------------------------------------------------ *)

let home = "local"
let kept = "system.replset"

let resume (server : Server.t) =
  match server.replica_set with
  | Some ({ configuration = None; _ } as s) ->
    let kept = Option.bind (Server.find server home) (fun e -> Option.bind (Engine.collection_opt e kept) (fun c -> Engine.find_one e c (Bson.doc []))) in
    s.configuration <- Option.bind kept (Configuration.kept ~name:s.name)
  | _ -> ()

let becomes (ask : Ask.t) (s : Replica_set.t) c =
  if not ask.server.read_only then begin
    let e = Server.get ask.server home in
    Engine.together e ~alone:true (fun tx ->
        let all = Engine.collection e kept in
        ignore (Engine.remove e ~tx all (Bson.doc []) : int);
        ignore (Engine.insert e ~tx all (Configuration.document c) : Bson.t))
  end;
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

(* ---- what only others could do ------------------------------------------------------------------------------- *)

let step_down_fields = Fields.[ ("secondaryCatchUpPeriodSecs", Number); ("force", Flag) ]

let step_down (ask : Ask.t) =
  ignore (set ask);
  let seconds = Option.bind (Bson.get ask.cmd ask.name) Fields.whole in
  if Option.value ~default:60 seconds <= Option.value ~default:10 (Fields.number ask.cmd "secondaryCatchUpPeriodSecs") then
    Refused.refuse 2 "stepdown period must be longer than secondaryCatchUpPeriodSecs";
  Refused.refuse 262 "No electable secondaries caught up: this is the only member of its replica set"

let rollback_id ask = ignore (set ask); Answer.values [ ("rbid", Int 1) ]
let as_primary why ask = ignore (set ask); Refused.refuse 95 "%s" why
