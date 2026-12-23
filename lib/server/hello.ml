open Burrow

(* ---- the time of a replica set ------------------------------------------------------------------------- *)

(* Drivers send it back with their next command, so that all members of a set agree on it. Here there is one. *)
let unsigned = Bson.doc [ ("hash", Binary { subtype = 0; data = String.make 20 '\000' }); ("keyId", Int64 0L) ]

let times (server : Server.t) operation =
  if server.replica_set = None then []
  else Answer.values [ ("$clusterTime", Bson.doc [ ("clusterTime", Member.timestamp (Clock.now ())); ("signature", unsigned) ]); ("operationTime", Member.timestamp operation) ]

(* ---- hello ------------------------------------------------------------------------------------------------ *)

let member (ask : Ask.t) (set : Replica_set.t) =
  let me = Member.me ask set in
  let last = Bson.doc [ ("ts", Member.timestamp (Clock.now ())); ("t", Int64 (Int64.of_int Replica_set.term)) ] in
  let at = Bson.Date (Int64.of_float (set.began *. 1000.)) in
  ( [ ("hosts", Bson.Array [ me ]); ("setName", String set.name); ("setVersion", Int (Replica_set.version set)) ],
    [ ("secondary", Bson.Bool false); ("primary", me); ("me", me); ("electionId", set.election);
      ("lastWrite", Bson.doc [ ("opTime", last); ("lastWriteDate", at); ("majorityOpTime", last); ("majorityWriteDate", at) ]) ] )

let fields =
  Fields.[ ("helloOk", Flag); ("client", Any); ("compression", Any); ("saslSupportedMechs", Any); ("speculativeAuthenticate", Object); ("loadBalanced", Flag);
           ("topologyVersion", Any); ("maxAwaitTimeMS", Any); ("hostInfo", Any); ("backpressure", Any) ]

let introduce (peer : Peer.t) client =
  if peer.program <> None then Query.Refused.refuse 186 "The client metadata document may only be sent in the first hello";
  Metadata.check (Some client);
  Peer.says peer client

let run (ask : Ask.t) =
  let old = match ask.cmd with Document (("hello", _) :: _) -> false | _ -> true in
  let before, after = match ask.server.replica_set with Some set -> member ask set | None -> ([], []) in
  Option.iter (introduce ask.peer) (List.assoc_opt "client" (Bson.fields ask.cmd));
  Answer.values
    ((if Fields.flag ask.cmd "helloOk" then [ ("helloOk", Bson.Bool true) ] else [])
    @ before
    @ [ ((if old then "ismaster" else "isWritablePrimary"), Bson.Bool true) ]
    @ after
    @ [ ("maxBsonObjectSize", Int Status.largest_document); ("maxMessageSizeBytes", Int ask.server.max_message_bytes);
        ("maxWriteBatchSize", Int Status.largest_batch); ("localTime", Answer.now ()); ("logicalSessionTimeoutMinutes", Int (int_of_float Session.lifetime / 60));
        ("connectionId", Int ask.peer.number); ("minWireVersion", Int 0); ("maxWireVersion", Int Status.wire_version);
        ("readOnly", Bool ask.server.read_only) ])
