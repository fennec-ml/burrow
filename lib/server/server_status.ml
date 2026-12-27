open Burrow
open Query

let long n = Bson.Int64 (Int64.of_int n)

(* ---- sections ------------------------------------------------------------------------------------------------ *)

let count which table = Hashtbl.fold (fun _ v n -> if which v then n + 1 else n) table 0
let is_working (p : Peer.t) = p.doing <> None

let is_writing (p : Peer.t) =
  match p.doing with
  | Some { command = Document ((name, _) :: _); _ } -> List.mem name [ "insert"; "update"; "delete"; "findAndModify"; "findandmodify"; "bulkWrite" ]
  | _ -> false

let connections (server : Server.t) =
  let current = Hashtbl.length server.peers in
  Bson.doc
    [ ("current", Int current); ("available", Int (server.most_connections - current)); ("totalCreated", Int (Peer.ever ()));
      ("rejected", Int (Counts.turned_away server.counts)); ("active", Int (count is_working server.peers)) ]

let transactions (server : Server.t) =
  let is_open (s : Session.t) = match s.last with Open (t, _) -> not (Transaction.is_over t) | _ -> false in
  let in_one (p : Peer.t) = match p.doing with Some { command; _ } -> Fields.there command "autocommit" | None -> false in
  let open_ = count is_open (Session.table server.sessions) in
  Metrics.transactions server.metrics ~open_ ~active:(min open_ (count in_one server.peers))

let global_lock (server : Server.t) ~up =
  let writers = count is_writing server.peers in
  let clients ~readers ~writers = Bson.doc [ ("total", Int (readers + writers)); ("readers", Int readers); ("writers", Int writers) ] in
  Bson.doc
    [ ("totalTime", long (int_of_float (up *. 1_000_000.))); ("currentQueue", clients ~readers:0 ~writers:0);
      ("activeClients", clients ~readers:(count is_working server.peers - writers) ~writers) ]

let compatibility =
  Scanf.sscanf Status.compatibility "%d.%d" (fun major minor -> Bson.doc [ ("major", Int major); ("minor", Int minor); ("transitioning", Int 0) ])

let storage_engine (server : Server.t) =
  Bson.doc
    [ ("name", String "burrow"); ("supportsCommittedReads", Bool true); ("supportsSnapshotReadConcern", Bool true); ("readOnly", Bool server.read_only);
      ("persistent", Bool true) ]

let memory () =
  let usage = Machine.usage () and megabytes n = Bson.Int (n / 1024 / 1024) in
  Bson.doc [ ("bits", Int 64); ("resident", megabytes usage.resident); ("virtual", megabytes usage.addresses); ("supported", Bool true) ]

(* what the databases that are open have removed by themselves *)
let expired (server : Server.t) =
  let all = List.map (fun (_, engine) -> Engine.expired engine) (Databases.opened server.databases) in
  let documents = List.fold_left (fun n (e : Engine.expired) -> n + e.documents) 0 all in
  let passes = List.fold_left (fun n (e : Engine.expired) -> max n e.passes) 0 all in
  Bson.doc [ ("deletedDocuments", long documents); ("passes", long passes) ]

let sections ~commands ~up (ask : Ask.t) : (string * (unit -> Bson.t)) list =
  let server = ask.server in
  let of_set f = Option.fold ~none:[] ~some:f server.replica_set in
  let repl set = Bson.Document (("topologyVersion", server.topology) :: Hello.of_member ask set ~primary:("isWritablePrimary", Bool true)) in
  [ ("asserts", fun () -> Metrics.asserts server.metrics); ("connections", fun () -> connections server) ]
  @ of_set (fun _ -> [ ("defaultRWConcern", fun () -> Bson.Document (Defaults.shown server.defaults)) ])
  @ [ ("extra_info", fun () -> Bson.doc [ ("note", String "fields vary by platform"); ("page_faults", Int (Machine.usage ()).faults) ]);
      ("featureCompatibilityVersion", fun () -> compatibility); ("globalLock", fun () -> global_lock server ~up);
      ("logicalSessionRecordCache", fun () -> Bson.doc [ ("activeSessionsCount", Int (Hashtbl.length (Session.table server.sessions))) ]);
      ("network", fun () -> Counts.traffic server.counts); ("opLatencies", fun () -> Metrics.latencies server.metrics);
      ("opcounters", fun () -> Counts.bson server.counts); ("opcountersRepl", fun () -> Counts.bson (Counts.create ())) ]
  @ of_set (fun set -> [ ("repl", fun () -> repl set) ])
  @ [ ("storageEngine", fun () -> storage_engine server); ("transactions", fun () -> transactions server); ("mem", memory);
      ("metrics", fun () -> Metrics.bson server.metrics ~commands:(commands ()) ~cursors:(Cursors.bson server.cursors) ~expired:(expired server)) ]

(* ---- all of it ------------------------------------------------------------------------------------------------- *)

let told ~commands (ask : Ask.t) cmd : (string * Bson.t) list =
  let up = Unix.gettimeofday () -. ask.server.started in
  let is_wanted name = match Bson.get cmd name with Some v -> Expr.truthy v | None -> not (Fields.flag cmd "none") in
  [ ("host", Bson.String (Status.host ask)); ("version", String Status.version); ("process", String "mongod"); ("pid", long (Unix.getpid ()));
    ("uptime", Float (Float.round up)); ("uptimeMillis", long (int_of_float (up *. 1000.))); ("uptimeEstimate", long (int_of_float up)); ("localTime", Answer.now ()) ]
  @ List.filter_map (fun (name, section) -> if is_wanted name then Some (name, section ()) else None) (sections ~commands ~up ask)

let run ~commands (ask : Ask.t) = Answer.values (told ~commands ask ask.cmd)

let timed name f =
  let start = Answer.now () in
  let told = f () in
  (name, Bson.Document ((("start", start) :: told) @ [ ("end", Answer.now ()) ]))

let diagnostic ~commands (ask : Ask.t) =
  let is_begun (set : Replica_set.t) = set.configuration <> None in
  let of_set () = if Option.fold ~none:false ~some:is_begun ask.server.replica_set then [ timed "replSetGetStatus" (fun () -> Member.state ask) ] else [] in
  let name, data = timed "data" (fun () -> let status = timed "serverStatus" (fun () -> told ~commands ask (Bson.doc [])) in status :: of_set ()) in
  Answer.values [ (name, data) ]
