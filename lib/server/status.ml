open Query

(* what drivers and tools expect of a server that has the commands and stages that are here *)
let version = "8.0.0"
let wire_version = 25
let compatibility = "8.0"
let largest_document = 16 * 1024 * 1024
let largest_batch = 100_000
let started = Unix.gettimeofday ()
let hostname = lazy (Unix.gethostname ())
let host (_ : Ask.t) = Lazy.force hostname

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
  let peer = ask.peer in
  let users = match peer.user with Some user -> [ Bson.doc [ ("user", String user); ("db", String "admin") ] ] | None -> [] in
  let info =
    [ ("authenticatedUsers", Bson.Array users); ("authenticatedUserRoles", Array (List.map Role.bson peer.roles)) ]
    @ if Fields.flag ask.cmd "showPrivileges" then [ ("authenticatedUserPrivileges", Bson.Array (List.concat_map Role.privileges peer.roles)) ] else []
  in
  Answer.values [ ("authInfo", Document info) ]

(* ---- what it is told to be -------------------------------------------------------------------------------------- *)

let parameters (ask : Ask.t) =
  [ ("featureCompatibilityVersion", Bson.doc [ ("version", String compatibility) ]); ("authenticationMechanisms", Array [ String "SCRAM-SHA-256" ]);
    ("maxBSONDepth", Int 200); ("cursorTimeoutMillis", Int64 600_000L); ("transactionLifetimeLimitSeconds", Int 60);
    ("logicalSessionRefreshMillis", Int 300_000); ("localLogicalSessionTimeoutMinutes", Int 30); ("enableTestCommands", Bool (ask.server.failing <> None));
    ("readOnly", Bool ask.server.read_only) ]

let get_parameter (ask : Ask.t) =
  let all = parameters ask in
  let wanted (name, _) = Bson.get ask.cmd name <> None in
  let everything = Bson.get ask.cmd "getParameter" = Some (String "*") || Fields.flag ask.cmd "allParameters" in
  match if everything then all else List.filter wanted all with
  | [] -> Refused.refuse 72 "no option found to get"
  | found -> Answer.values found

let set_parameter (ask : Ask.t) =
  let first = List.find_opt (fun (name, _) -> not (List.mem name [ "setParameter"; "comment"; "$db"; "lsid"; "$clusterTime"; "$readPreference" ])) (Bson.fields ask.cmd) in
  match first with
  | None -> Refused.refuse 72 "no option found to set, use help:true to see options "
  | Some (name, _) when List.mem_assoc name (parameters ask) -> Refused.refuse 20 "not allowed to change [%s] at runtime" name
  | Some (name, _) -> Refused.refuse 72 "attempted to set unrecognized parameter [%s], use help:true to see options " name

(* what a program that opens an endpoint says to it is not said on a command line, but there it would look like this *)
let command_line (ask : Ask.t) =
  let set = if ask.server.failing = None then [] else [ ("setParameter", Bson.doc [ ("enableTestCommands", String "1") ]) ] in
  Answer.values [ ("argv", Array []); ("parsed", Document set) ]

let fail_point (ask : Ask.t) =
  match ask.server.failing with
  | Some failing -> Failing.configure failing ask.cmd
  | None -> Refused.refuse 59 "no such command: '%s'" ask.name

let log (ask : Ask.t) =
  match Bson.get ask.cmd "getLog" with
  | Some (String "*") -> Answer.values [ ("names", Array [ String "global"; String "startupWarnings" ]) ]
  | Some (String ("global" | "startupWarnings")) -> Answer.values [ ("totalLinesWritten", Int 0); ("log", Array []) ]
  | Some (String name) -> Refused.refuse 96 "No log named '%s'" name
  | _ -> Refused.refuse 14 "Argument to getLog must be of type String"

let profile_fields = Fields.[ ("slowms", Any); ("sampleRate", Any); ("filter", Any) ]

(* Commands that are slow go to who made the endpoint, not into a collection. *)
let profile (ask : Ask.t) =
  (match Fields.number ask.cmd "profile" with
   | Some (0 | -1) -> ()
   | _ -> Refused.refuse 72 "Burrow has no profiler");
  Answer.values [ ("was", Int 0); ("slowms", Int 100); ("sampleRate", Float 1.) ]

let default_concerns (ask : Ask.t) =
  if ask.server.replica_set = None then Refused.refuse 51300 "'getDefaultRWConcern' is not supported on standalone nodes.";
  Answer.values
    [ ("defaultReadConcern", Bson.doc [ ("level", String "local") ]); ("defaultWriteConcern", Bson.doc [ ("w", String "majority"); ("wtimeout", Int 0) ]);
      ("defaultWriteConcernSource", String "implicit"); ("defaultReadConcernSource", String "implicit"); ("localUpdateWallClockTime", Answer.now ()) ]
