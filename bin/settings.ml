type tls = {
  certificate : string;
  authorities : string option;
  any_certificate : bool;
  no_certificate : bool;
  plain_too : bool;
  versions : [ `TLS_1_2 | `TLS_1_3 ] list;
}

type log = { file : string option; append : bool; reopen : bool; utc : bool }

type t = {
  directory : string option;
  port : int;
  hosts : string list;
  socket : (string * int) option;
  most_connections : int;
  tls : tls option;
  login_needed : bool;
  javascript : bool;
  key_file : string option;
  replica_set : string option;
  changes : Burrow.Oplog.reach option;
  slow_ms : int;
  profiling : Burrow_server.profiling;
  parameters : (string * string) list;
  test_commands : bool;
  log : log;
  fork : bool;
  pid_file : string option;
  time_zones : string option;
  given : Bson.t;
  without_effect : (string * string) list;
}

exception Refused of int * string

let refuse code fmt = Printf.ksprintf (fun why -> raise (Refused (code, why))) fmt

(* ---- what was given --------------------------------------------------------------------------------- *)

let text given key = match List.assoc_opt key given with Some (Bson.String s) -> Some s | _ -> None
let number given key ~default = match List.assoc_opt key given with Some (Bson.Int n) -> n | _ -> default
let flag ?(default = false) given key = match List.assoc_opt key given with Some (Bson.Bool b) -> b | _ -> default

let some_number given key = Option.bind (List.assoc_opt key given) Bson.as_float

let one_of given key ~default values =
  match text given key with
  | None -> default
  | Some value -> (
    match List.assoc_opt value values with
    | Some v -> v
    | None -> refuse 2 "unsupported value for %s: \"%s\", which can be %s" key value (String.concat ", " (List.map fst values)))

let between given key least most ~default =
  let n = number given key ~default in
  if n < least then refuse 2 "%s must be greater than or equal to %d" key least;
  if n > most then refuse 2 "%s must be less than or equal to %d" key most;
  n

(* documents within documents, as the keys say *)
let rec nested given =
  let first key =
    match String.index_opt key '.' with
    | Some i -> (String.sub key 0 i, Some (String.sub key (i + 1) (String.length key - i - 1)))
    | None -> (key, None)
  in
  let names = List.sort_uniq String.compare (List.map (fun (key, _) -> fst (first key)) given) in
  let under name = List.filter_map (fun (key, v) -> match first key with n, Some rest when n = name -> Some (rest, v) | _ -> None) given in
  Bson.Document (List.map (fun name -> (name, match List.assoc_opt name given with Some v -> v | None -> nested (under name))) names)

(* ---- what it means ------------------------------------------------------------------------------------- *)

let everywhere = [ "0.0.0.0" ]

let hosts given =
  let ipv6 = flag given "net.ipv6" in
  let names = String.split_on_char ',' (Option.value ~default:"localhost" (text given "net.bindIp")) in
  let one name =
    match String.trim name with
    | "" -> []
    | "*" -> everywhere @ if ipv6 then [ "::" ] else []
    | "localhost" -> "127.0.0.1" :: (if ipv6 then [ "::1" ] else [])
    | host -> [ host ]
  in
  let add all host = if List.mem host all then all else all @ [ host ] in
  List.fold_left add [] (List.concat_map one names)

let tls given =
  let named = text given in
  let mode =
    one_of given "net.tls.mode" ~default:`Off
      [ ("disabled", `Off); ("allowTLS", `Both); ("allowSSL", `Both); ("preferTLS", `Both); ("preferSSL", `Both); ("requireTLS", `Only); ("requireSSL", `Only) ]
  in
  match (mode, named "net.tls.certificateKeyFile") with
  | `Off, Some _ -> refuse 2 "--tlsCertificateKeyFile does nothing by itself: --tlsMode requireTLS says that clients have to encrypt"
  | `Off, None -> None
  | _, None -> refuse 2 "--tlsMode needs --tlsCertificateKeyFile, a file in PEM with the certificate of the server and its private key"
  | mode, Some certificate ->
    let disabled = List.map String.trim (String.split_on_char ',' (Option.value ~default:"" (named "net.tls.disabledProtocols"))) in
    let versions = List.filter_map (fun (name, v) -> if List.mem name disabled then None else Some v) [ ("TLS1_2", `TLS_1_2); ("TLS1_3", `TLS_1_3) ] in
    if versions = [] then refuse 2 "there is no version of TLS left to speak";
    let authorities = match named "net.tls.clusterCAFile" with Some file -> Some file | None -> named "net.tls.CAFile" in
    Some
      { certificate; authorities; versions; plain_too = mode = `Both; any_certificate = flag given "net.tls.allowInvalidCertificates";
        no_certificate = flag given "net.tls.allowConnectionsWithoutCertificates" }

let usual_log = { file = None; append = false; reopen = false; utc = false }

let log given =
  let file = text given "systemLog.path" in
  let append = flag given "systemLog.logAppend" and reopen = one_of given "systemLog.logRotate" ~default:false [ ("rename", false); ("reopen", true) ] in
  (match (text given "systemLog.destination", file) with
   | Some "syslog", _ -> refuse 2 "Burrow writes its log to a file or to the standard output, and not to the syslog"
   | Some "file", None -> refuse 2 "systemLog.path is required if systemLog.destination is to a file"
   | (None | Some "file"), _ -> ()
   | Some other, _ -> refuse 2 "systemLog.destination expects one of 'syslog' or 'file', and not '%s'" other);
  if reopen && not append then refuse 2 "logAppend must equal true if logRotate is set to reopen";
  ignore (between given "systemLog.verbosity" 0 5 ~default:0);
  { file; append; reopen; utc = one_of given "systemLog.timeStampFormat" ~default:false [ ("iso8601-local", false); ("iso8601-utc", true) ] }

let directory given =
  match text given "storage.engine" with
  | Some ("inMemory" | "ephemeralForTest") -> None
  | None | Some ("wiredTiger" | "burrow") -> Some (Option.value ~default:"/data/db" (text given "storage.dbPath"))
  | Some other -> refuse 2 "Cannot start server with an unknown storage engine: %s" other

let profiling given =
  let key name = "operationProfiling." ^ name in
  let sample_rate = match List.assoc_opt (key "slowOpSampleRate") given with Some v -> Option.value ~default:1. (Bson.as_float v) | None -> 1. in
  if sample_rate < 0. || sample_rate > 1. then refuse 2 "%s must be from 0.0 to 1.0" (key "slowOpSampleRate");
  let filter_of text =
    match Ejson.of_string_opt text with Some (Document _ as filter) -> filter | _ -> refuse 2 "%s must be a document in JSON" (key "filter")
  in
  let what = one_of given (key "mode") ~default:`Nothing [ ("off", `Nothing); ("slowOp", `Slow); ("all", `All) ] in
  match Burrow_server.profiling ~sample_rate ?filter:(Option.map filter_of (text given (key "filter"))) what with
  | profiling -> profiling
  | exception Query.Refused.Refused (code, why) -> refuse code "%s: %s" (key "filter") why

let effect_of (key, _) =
  match Options.by_key key with
  | Some { use = Idle why; _ } -> Some (key, why)
  | Some { use = Refused why; names; _ } -> refuse 72 "Burrow does not have the option %s: %s" (match names with name :: _ -> "--" ^ name | [] -> key) why
  | Some { use = Used; _ } -> None
  | None -> if String.starts_with ~prefix:"systemLog.component." key then Some (key, Options.about_mongod) else None

let is_given t key = List.fold_left (fun v name -> Option.bind v (fun v -> Bson.get v name)) (Some t.given) (String.split_on_char '.' key) <> None

(* some settings have a parameter for the time after the start as well *)
let parameter (key, v) =
  let prefix = "setParameter." in
  match (key, v) with
  | "systemLog.quiet", Bson.Bool quiet -> Some ("quiet", string_of_bool quiet)
  | "systemLog.verbosity", Int level -> Some ("logLevel", string_of_int level)
  | key, String value when String.starts_with ~prefix key -> Some (String.sub key (String.length prefix) (String.length key - String.length prefix), value)
  | _ -> None

let changes given =
  match (some_number given "replication.oplogSizeMB", some_number given "storage.oplogMinRetentionHours") with
  | None, None -> None
  | Some size, _ when size <= 0. -> refuse 2 "bad --oplogSize, arg must be greater than 0,found: %g" size
  | _, Some hours when hours < 0. -> refuse 2 "storage.oplogMinRetentionHours must be greater than or equal to 0"
  | megabytes, hours -> Some (Burrow.Oplog.resized ?megabytes ?hours Burrow.Oplog.usual)

let is_for_tests (name, _) = name = "enableTestCommands"

let of_given given =
  let is_no_address (key, _) = not (List.mem key [ "net.bindIp"; "net.bindIpAll" ]) in
  let given = if flag given "net.bindIpAll" then ("net.bindIp", Bson.String "*") :: List.filter is_no_address given else given in
  let without_effect = List.filter_map effect_of given and key_file = text given "security.keyFile" in
  let login_needed = one_of given "security.authorization" ~default:(key_file <> None) [ ("enabled", true); ("disabled", false) ] in
  let for_tests, parameters = List.partition is_for_tests (List.filter_map parameter given) in
  let fork = flag given "processManagement.fork" and log = log given in
  if fork && log.file = None then refuse 2 "--fork has to be used with --logpath";
  let socket =
    if flag ~default:true given "net.unixDomainSocket.enabled" then
      Some (Option.value ~default:"/tmp" (text given "net.unixDomainSocket.pathPrefix"), number given "net.unixDomainSocket.filePermissions" ~default:0o700)
    else None
  in
  { directory = directory given; port = between given "net.port" 0 65535 ~default:27017; hosts = hosts given; socket;
    most_connections = between given "net.maxIncomingConnections" 5 max_int ~default:1_000_000; tls = tls given; login_needed;
    javascript = flag ~default:true given "security.javascriptEnabled"; key_file;
    replica_set = (match text given "replication.replSet" with Some name -> Some name | None -> text given "replication.replSetName"); changes = changes given;
    slow_ms = between given "operationProfiling.slowOpThresholdMs" (-1) max_int ~default:100; profiling = profiling given; parameters;
    test_commands = List.exists (fun (_, value) -> not (List.mem value [ "0"; "false" ])) for_tests; log; fork;
    pid_file = text given "processManagement.pidFilePath"; time_zones = text given "processManagement.timeZoneInfo"; given = nested given; without_effect }

(* as [--auth --noauth] does; the last of several [-v] counts *)
let rec without_contradiction = function
  | [] -> []
  | (key, v) :: rest -> (
    match List.assoc_opt key rest with
    | None -> (key, v) :: without_contradiction rest
    | Some other when other = v || key = "systemLog.verbosity" -> without_contradiction rest
    | Some other -> refuse 2 "%s cannot be both %s and %s" key (Ejson.to_relaxed_string v) (Ejson.to_relaxed_string other))

(* What stands on the command line counts more than what is in the file. *)
let of_command_line (line : Command_line.t) =
  let given = without_contradiction line.given in
  match line.config with
  | None -> of_given given
  | Some file ->
    let more = List.filter (fun (key, _) -> not (List.mem_assoc key given)) (Config_file.read file) in
    of_given ((("config", Bson.String file) :: given) @ more)

let%fixture settings ?file args =
  let given args = of_command_line (Command_line.parse args) in
  match file with
  | None -> given args
  | Some text -> Hunt_unit.with_files [ ("conf", text) ] (fun dir -> given ("--config" :: Filename.concat dir "conf" :: args))

let%fixture not_so code expected f =
  Hunt_unit.check_raises expected (function Refused (n, why) -> n = code && Hunt_unit.contains why expected | _ -> false) f

let%fixture listens_to expected got = Hunt_unit.check_eq "the hosts" ~show:(String.concat " ") ~expected ~got:got.hosts

let%test_unit "what is refused" =
  not_so 2 "net.port must be less than or equal to 65535" (fun () -> settings [ "--port"; "70000" ]);
  not_so 2 "--fork has to be used with --logpath" (fun () -> settings [ "--fork" ]);
  not_so 2 "unknown storage engine: rocksdb" (fun () -> settings [ "--storageEngine"; "rocksdb" ]);
  not_so 2 "--tlsMode requireTLS" (fun () -> settings [ "--tlsCertificateKeyFile"; "x" ]);
  not_so 2 "needs --tlsCertificateKeyFile" (fun () -> settings [ "--tlsMode"; "requireTLS" ])

let%test_unit "where it listens" =
  let open Hunt_unit in
  listens_to [ "127.0.0.1" ] (settings []);
  listens_to [ "127.0.0.1"; "::1" ] (settings [ "--ipv6" ]);
  listens_to [ "0.0.0.0" ] (settings [ "--bind_ip_all" ]);
  listens_to [ "0.0.0.0"; "::" ] (settings [ "--bind_ip_all"; "--ipv6" ]);
  listens_to [ "0.0.0.0" ] (settings [ "--bind_ip"; "*" ]);
  listens_to [ "127.0.0.1"; "db.example" ] (settings [ "--bind_ip"; "localhost,db.example, 127.0.0.1" ]);
  check "and in the file system" ((settings []).socket = Some ("/tmp", 0o700));
  check "elsewhere" ((settings [ "--unixSocketPrefix"; "/run"; "--filePermissions"; "0777" ]).socket = Some ("/run", 0o777));
  check "or not" ((settings [ "--nounixsocket" ]).socket = None)

let%test_unit "in memory, and who has to log in" =
  let open Hunt_unit in
  check "/data/db" ((settings []).directory = Some "/data/db");
  check "in memory" ((settings [ "--memory" ]).directory = None);
  check "the storage engine of MongoDB for that" ((settings [ "--storageEngine"; "inMemory"; "--dbpath"; "/d" ]).directory = None);
  check "everybody" (not (settings []).login_needed);
  check "--auth" (settings [ "--auth" ]).login_needed;
  check "a key file" (settings [ "--keyFile"; "/key" ]).login_needed;
  not_so 2 "security.authorization cannot be both" (fun () -> settings [ "--auth"; "--noauth" ])

let%fixture file =
  {|# as a package for Debian has it, with a few more
storage:
  dbPath: /var/lib/mongodb
  journal:
    enabled: true
  wiredTiger:
    engineConfig: { cacheSizeGB: 0.5 }
systemLog:
  destination: file
  logAppend: true
  path: "/var/log/mongodb/mongod.log"   # quoted
net:
  port: 27018
  bindIp: 127.0.0.1,::1
processManagement:
  timeZoneInfo: '/usr/share/it''s here'
security: {authorization: enabled}
replication:
  replSetName: "rs0"
setParameter:
  ttlMonitorSleepSecs: 5
|}

let%test_unit "a configuration file" =
  let open Hunt_unit in
  let got = settings ~file [] in
  check "the directory" (got.directory = Some "/var/lib/mongodb");
  check "the port" (got.port = 27018);
  listens_to [ "127.0.0.1"; "::1" ] got;
  check "the log" (got.log = { file = Some "/var/log/mongodb/mongod.log"; append = true; reopen = false; utc = false });
  check "login" got.login_needed;
  check "the replica set" (got.replica_set = Some "rs0");
  check "the time zones" (got.time_zones = Some "/usr/share/it's here");
  check "parameters" (got.parameters = [ ("ttlMonitorSleepSecs", "5") ]);
  let part v name = Option.bind v (fun v -> Bson.get v name) in
  check "all as it was given" (List.fold_left part (Some got.given) [ "storage"; "wiredTiger"; "engineConfig"; "cacheSizeGB" ] = Some (Bson.Float 0.5));
  check "what makes no difference is said" (List.mem_assoc "storage.wiredTiger.engineConfig.cacheSizeGB" got.without_effect);
  check "the command line has the last word" ((settings ~file [ "--port"; "4000" ]).port = 4000);
  check "JSON is YAML" ((settings ~file:{|{"net": {"port": 4000}, "storage": {"dbPath": "/d"}}|} []).port = 4000);
  check "the names that TLS had" ((settings ~file:"net:\n  ssl: {mode: requireSSL, PEMKeyFile: /pem}" []).tls <> None);
  listens_to [ "127.0.0.1"; "10.0.0.5" ] (settings ~file:"net:\n  bindIp: localhost,10.0.0.5   # a comma is a part of it" []);
  check "the form of long ago" ((settings ~file:"port = 4000\nauth = true\n" []).port = 4000);
  check "a parameter" ((settings [ "--setParameter"; "a=1"; "--setParameter"; "b=x=y" ]).parameters = [ ("a", "1"); ("b", "x=y") ]);
  not_so 2 "security.authorization" (fun () -> settings ~file:"security:\n  authorization: yes" [])

let%test_unit "what would not be what was asked for" =
  let burrow_has_no option args = not_so 72 ("Burrow does not have the option --" ^ option) (fun () -> settings args) in
  burrow_has_no "notablescan" [ "--notablescan" ];
  burrow_has_no "repair" [ "--repair" ];
  burrow_has_no "tlsFIPSMode" [ "--tlsMode"; "requireTLS"; "--tlsCertificateKeyFile"; "x"; "--tlsFIPSMode" ];
  not_so 72 "cannot be part of a sharded cluster" (fun () -> settings [ "--shardsvr" ])
