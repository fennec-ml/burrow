open Burrow

(* ---- the time of a replica set ------------------------------------------------------------------------- *)

(* Drivers send it back with their next command, so that all members of a set agree on it. Here there is one. *)
let unsigned = Bson.doc [ ("hash", Binary { subtype = 0; data = String.make 20 '\000' }); ("keyId", Int64 0L) ]

let times (server : Server.t) operation =
  if server.replica_set = None then []
  else Answer.values [ ("$clusterTime", Bson.doc [ ("clusterTime", Answer.time (Clock.now ())); ("signature", unsigned) ]); ("operationTime", Answer.time operation) ]

(* ---- hello ------------------------------------------------------------------------------------------------ *)

let member (ask : Ask.t) (set : Replica_set.t) =
  let me = Member.me ask set in
  let now = Clock.now () in
  let last = Bson.doc [ ("ts", Answer.time now); ("t", Int64 (Int64.of_int Replica_set.term)) ] and at = Bson.Date (Int64.of_int (fst now * 1000)) in
  ( [ ("hosts", Bson.Array [ me ]); ("setName", String set.name); ("setVersion", Int (Replica_set.version set)) ],
    [ ("secondary", Bson.Bool false); ("primary", me); ("me", me); ("electionId", set.election);
      ("lastWrite", Bson.doc [ ("opTime", last); ("lastWriteDate", at); ("majorityOpTime", last); ("majorityWriteDate", at) ]) ] )

(* A driver asks with what it knows, and is answered at once if that is not so any more, and otherwise after a while. *)
let wait (ask : Ask.t) =
  match (Fields.object_opt ask.cmd "topologyVersion", Fields.number ask.cmd "maxAwaitTimeMS") with
  | None, None -> ()
  | Some _, None -> Refused.refuse 31368 "A request with a 'topologyVersion' must include 'maxAwaitTimeMS'"
  | None, Some _ -> Refused.refuse 31368 "A request with 'maxAwaitTimeMS' must include a 'topologyVersion'"
  | Some known, Some ms ->
    let counter = Option.get (Fields.long known "counter") and here = ask.server.topology in
    if counter < 0L then Refused.refuse 31372 "topologyVersion must have a non-negative counter";
    if Bson.get known "processId" = Bson.get here "processId" then begin
      let ours = Option.get (Fields.long here "counter") in
      if counter > ours then
        Refused.refuse 31382 "Received a topology version with counter: %Ld which is greater than the server topology version counter: %Ld" counter ours;
      Running.waiting ask.running (fun () -> Eio_unix.sleep (float_of_int ms /. 1000.))
    end

let topology = Fields.(make ~needed:[ "counter"; "processId" ] [ ("processId", Id); ("counter", Long) ])

let fields =
  Fields.[ ("helloOk", Flag); ("client", Any); ("compression", Any); ("saslSupportedMechs", Any); ("speculativeAuthenticate", Object); ("loadBalanced", Flag);
           ("topologyVersion", Part topology); ("maxAwaitTimeMS", Count); ("hostInfo", Any); ("backpressure", Any) ]

let introduce (peer : Peer.t) client =
  if peer.program <> None then Query.Refused.refuse 186 "The client metadata document may only be sent in the first hello";
  Metadata.check (Some client);
  Peer.says peer client

let run (ask : Ask.t) =
  wait ask;
  let old = match ask.cmd with Document (("hello", _) :: _) -> false | _ -> true in
  let before, after = match ask.server.replica_set with Some set -> member ask set | None -> ([], []) in
  Option.iter (introduce ask.peer) (List.assoc_opt "client" (Bson.fields ask.cmd));
  Answer.values
    ((if Fields.flag ask.cmd "helloOk" then [ ("helloOk", Bson.Bool true) ] else [])
    @ [ ("topologyVersion", ask.server.topology) ]
    @ before
    @ [ ((if old then "ismaster" else "isWritablePrimary"), Bson.Bool true) ]
    @ after
    @ [ ("maxBsonObjectSize", Int Status.largest_document); ("maxMessageSizeBytes", Int ask.server.max_message_bytes);
        ("maxWriteBatchSize", Int Status.largest_batch); ("localTime", Answer.now ()); ("logicalSessionTimeoutMinutes", Int (int_of_float Session.lifetime / 60));
        ("connectionId", Int ask.peer.number); ("minWireVersion", Int 0); ("maxWireVersion", Int Status.wire_version);
        ("readOnly", Bool ask.server.read_only) ])
