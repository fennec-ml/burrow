open Query

(* what drivers and tools expect of a server that has the commands and stages that are here *)
let version = "8.0.0"
let wire_version = 25
let compatibility = "8.0"
let largest_document = 16 * 1024 * 1024
let largest_batch = 100_000
let started = Unix.gettimeofday ()
let hostname = lazy (Unix.gethostname ())

(* the port is said if it is not the usual one *)
let host (ask : Ask.t) =
  let name = Lazy.force hostname and reached = Lazy.force ask.peer.reached in
  match String.rindex_opt reached ':' with
  | None -> name
  | Some i ->
    let port = String.sub reached i (String.length reached - i) in
    if port = Printf.sprintf ":%d" Url.default_port then name else name ^ port

let version_array =
  Bson.Array (List.map (fun n -> Bson.Int (int_of_string n)) (String.split_on_char '.' version) @ [ Bson.Int 0 ])

let about ask = Bson.doc [ ("host", String (host ask)); ("version", String version); ("gitVersion", String "burrow") ]

let build_info _ =
  Answer.values
    [ ("version", String version); ("gitVersion", String "burrow"); ("modules", Array [ String "burrow" ]); ("allocator", String "ocaml");
      ("javascriptEngine", String "none"); ("versionArray", version_array); ("bits", Int 64); ("debug", Bool false); ("maxBsonObjectSize", Int largest_document);
      ("storageEngines", Array [ String "burrow" ]) ]

(* ---- how it is doing ------------------------------------------------------------------------------------ *)

let memory () =
  let words = (Gc.quick_stat ()).heap_words in
  Bson.doc [ ("bits", Int 64); ("resident", Int (words * (Sys.word_size / 8) / 1_000_000)); ("supported", Bool true) ]

let server_status (ask : Ask.t) =
  let server = ask.server in
  let up = Unix.gettimeofday () -. started in
  let count which = Hashtbl.fold (fun _ (s : Session.t) n -> if which s.last then n + 1 else n) (Session.table server.sessions) 0 in
  let opened = count (function Session.Open _ -> true | _ -> false) in
  let active = Hashtbl.fold (fun _ (p : Peer.t) n -> if p.doing <> None then n + 1 else n) server.peers 0 in
  Answer.values
    [ ("host", String (host ask)); ("version", String version); ("process", String "mongod"); ("pid", Int64 (Int64.of_int (Unix.getpid ())));
      ("uptime", Float (Float.round up)); ("uptimeMillis", Int64 (Int64.of_float (up *. 1000.))); ("uptimeEstimate", Int64 (Int64.of_float up)); ("localTime", Answer.now ());
      ("connections",
       Bson.doc [ ("current", Int (Hashtbl.length server.peers)); ("available", Int (server.most_connections - Hashtbl.length server.peers));
                  ("totalCreated", Int (Peer.ever ())); ("active", Int active) ]);
      ("logicalSessionRecordCache", Bson.doc [ ("activeSessionsCount", Int (count (fun _ -> true))) ]);
      ("mem", memory ());
      ("metrics", Bson.doc [ ("cursor", Bson.doc [ ("open", Bson.doc [ ("total", Int (Cursors.count server.cursors)) ]) ]) ]);
      ("opcounters", Counts.bson server.counts);
      ("storageEngine", Bson.doc [ ("name", String "burrow"); ("supportsCommittedReads", Bool true); ("persistent", Bool true) ]);
      ("transactions", Bson.doc [ ("currentOpen", Int64 (Int64.of_int opened)) ]) ]

let host_info ask =
  Answer.values
    [ ("system",
       Bson.doc [ ("currentTime", Answer.now ()); ("hostname", String (host ask)); ("cpuAddrSize", Int 64); ("numCores", Int (Domain.recommended_domain_count ())) ]);
      ("os", Bson.doc [ ("type", String Sys.os_type) ]); ("extra", Bson.doc []) ]

let connection_status (ask : Ask.t) =
  let users, roles, privileges =
    match ask.peer.account with Some a when a.there -> ([ Account.bson a ], List.map Role.bson a.inherited, List.map Privilege.bson a.privileges) | _ -> ([], [], [])
  in
  let info =
    [ ("authenticatedUsers", Bson.Array users); ("authenticatedUserRoles", Array roles) ]
    @ if Fields.flag ask.cmd "showPrivileges" then [ ("authenticatedUserPrivileges", Bson.Array privileges) ] else []
  in
  Answer.values [ ("authInfo", Document info) ]

let fail_point (ask : Ask.t) =
  match ask.server.failing with
  | Some failing -> Failing.configure failing ask.cmd
  | None -> Refused.refuse 59 "no such command: '%s'" ask.name

(* ---- commands that are slow ------------------------------------------------------------------------------------- *)

let profile_fields = Fields.[ ("profile", Number); ("slowms", Number); ("sampleRate", Number); ("filter", Any) ]
let usual_slow_ms = 100

(* They go to who made the endpoint, not into a collection. *)
let profile (ask : Ask.t) =
  let tuning = ask.server.tuning in
  (match Fields.number ask.cmd "profile" with
   | Some (1 | 2) -> Refused.refuse 72 "Burrow has no profiler: what is slower than slowms goes to the log"
   | _ -> ());
  let was = Option.value ~default:usual_slow_ms tuning.slow_ms in
  Option.iter (fun ms -> tuning.slow_ms <- Some ms) (Fields.number ask.cmd "slowms");
  Answer.values [ ("was", Int 0); ("slowms", Int was); ("sampleRate", Float 1.) ]

let default_concerns (ask : Ask.t) =
  if ask.server.replica_set = None then Refused.refuse 51300 "'getDefaultRWConcern' is not supported on standalone nodes.";
  Answer.values
    [ ("defaultReadConcern", Bson.doc [ ("level", String "local") ]); ("defaultWriteConcern", Bson.doc [ ("w", String "majority"); ("wtimeout", Int 0) ]);
      ("defaultWriteConcernSource", String "implicit"); ("defaultReadConcernSource", String "implicit"); ("localUpdateWallClockTime", Answer.now ()) ]
