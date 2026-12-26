type kind = Flag | Whole | Octal | Number | Text of string | Mode
type use = Used | Idle of string | Refused of string
type t = { key : string; names : string list; kind : kind; use : use; help : string }

let used key names kind help = { key; names; kind; use = Used; help }
let idle why key names kind = { key; names; kind; use = Idle why; help = "" }
let refused why key names kind = { key; names; kind; use = Refused why; help = "" }
let directory = Text "DIR"
let file = Text "FILE"
let name = Text "NAME"
let text = Text "TEXT"

(* ---- what Burrow does ----------------------------------------------------------------------------------- *)

let general =
  [ used "storage.dbPath" [ "dbpath" ] directory "the directory of the databases, /data/db if not given";
    used "storage.engine" [ "storageEngine" ] name "inMemory keeps nothing after its end, as --memory does; wiredTiger is taken for Burrow's own";
    used "replication.replSet" [ "replSet" ] name "clients see a replica set of one with this name, as many want before they use transactions";
    used "replication.replSetName" [ "replSetName" ] name "the same";
    used "replication.oplogSizeMB" [ "oplogSize" ] Whole "how large the log of all changes may become, which change streams read: 1024 if not given";
    used "storage.oplogMinRetentionHours" [ "oplogMinRetentionHours" ] Number "changes of the last hours stay in it, however large it becomes";
    used "security.authorization" [] text "enabled: everybody has to log in, as --auth says";
    used "security.keyFile" [ "keyFile" ] file "implies --auth; there are no other members that it could be for";
    used "security.javascriptEnabled" [] Flag "false: no $where, $function, $accumulator and mapReduce, as --noscripting says";
    used "operationProfiling.slowOpThresholdMs" [ "slowms" ] Whole "commands that take so many milliseconds go to the log, 100 if not given";
    used "operationProfiling.slowOpSampleRate" [ "slowOpSampleRate" ] Number "how many of them, from 0 to 1";
    used "operationProfiling.filter" [ "profileFilter" ] (Text "JSON") "these instead, as a query about the documents of system.profile in JSON";
    used "operationProfiling.mode" [ "profile" ] Mode "0 off, 1 slowOp or 2 all: what is recorded in system.profile of each database";
    used "processManagement.fork" [ "fork" ] Flag "goes to the background once it can be reached; needs --logpath";
    used "processManagement.pidFilePath" [ "pidfilepath" ] file "writes its process id into this file";
    used "processManagement.timeZoneInfo" [ "timeZoneInfo" ] directory "the directory of the time zones, if the system has it elsewhere" ]

let network =
  [ used "net.port" [ "port" ] Whole "27017 if not given";
    used "net.bindIp" [ "bind_ip" ] (Text "HOSTS") "names and addresses to listen on, with commas between: localhost if not given, * for all";
    used "net.bindIpAll" [ "bind_ip_all" ] Flag "listens on all addresses";
    used "net.ipv6" [ "ipv6" ] Flag "on those of IPv6 too";
    used "net.maxIncomingConnections" [ "maxConns" ] Whole "more connections at a time are turned away";
    used "net.unixDomainSocket.enabled" [] Flag "false: no socket in the file system, as --nounixsocket says";
    used "net.unixDomainSocket.pathPrefix" [ "unixSocketPrefix" ] directory "the directory of the socket mongodb-27017.sock, /tmp if not given";
    used "net.unixDomainSocket.filePermissions" [ "filePermissions" ] Octal "of that socket, 0700 if not given" ]

let encryption =
  [ used "net.tls.mode" [ "tlsMode"; "sslMode" ] (Text "MODE") "disabled, allowTLS, preferTLS or requireTLS";
    used "net.tls.certificateKeyFile" [ "tlsCertificateKeyFile"; "sslPEMKeyFile" ] file "a certificate and its key in one file, in PEM";
    used "net.tls.CAFile" [ "tlsCAFile"; "sslCAFile" ] file "clients have to show a certificate that one of these has signed";
    used "net.tls.clusterCAFile" [ "tlsClusterCAFile"; "sslClusterCAFile" ] file "these instead, if given";
    used "net.tls.allowConnectionsWithoutCertificates" [ "tlsAllowConnectionsWithoutCertificates"; "sslAllowConnectionsWithoutCertificates" ] Flag
      "clients without a certificate are let in too";
    used "net.tls.allowInvalidCertificates" [ "tlsAllowInvalidCertificates"; "sslAllowInvalidCertificates" ] Flag "so are those with any";
    used "net.tls.disabledProtocols" [ "tlsDisabledProtocols"; "sslDisabledProtocols" ] (Text "NAMES") "of TLS1_2 and TLS1_3 those that are not to be spoken" ]

let logging =
  [ used "systemLog.destination" [] text "file: into the file that path names";
    used "systemLog.path" [ "logpath" ] file "a file for the log instead of the standard output";
    used "systemLog.logAppend" [ "logappend" ] Flag "goes on in the file that is there, instead of renaming it";
    used "systemLog.logRotate" [ "logRotate" ] (Text "HOW") "what SIGUSR1 does to the file: rename it, or reopen it because someone else has";
    used "systemLog.timeStampFormat" [ "timeStampFormat" ] (Text "HOW") "iso8601-local or iso8601-utc";
    used "systemLog.quiet" [ "quiet" ] Flag "without the connections that come and go";
    used "systemLog.verbosity" [] Whole "0 to 5, as -v to -vvvvv say: from 1 on with every command, however long it took" ]

(* ---- what makes no difference here ------------------------------------------------------------------------- *)

let stores_with_lmdb = "Burrow keeps its data with LMDB, and the system decides how much of it stays in memory"
let saves_often = "Burrow saves what was written ten times a second, and at once if a client asks for it with j: true or w: majority"
let one_server = "Burrow is one server, and there are no other members that this could be about"
let uncompressed = "Burrow answers without compression, which clients take"
let about_mongod = "it is about the inside of mongod"

let without_effect =
  [ idle stores_with_lmdb "storage.wiredTiger.engineConfig.cacheSizeGB" [ "wiredTigerCacheSizeGB" ] Number;
    idle stores_with_lmdb "storage.wiredTiger.engineConfig.cacheSizePct" [ "wiredTigerCacheSizePct" ] Number;
    idle stores_with_lmdb "storage.wiredTiger.engineConfig.journalCompressor" [ "wiredTigerJournalCompressor" ] text;
    idle stores_with_lmdb "storage.wiredTiger.engineConfig.directoryForIndexes" [ "wiredTigerDirectoryForIndexes" ] Flag;
    idle stores_with_lmdb "storage.wiredTiger.engineConfig.zstdCompressionLevel" [ "zstdDefaultCompressionLevel" ] Whole;
    idle stores_with_lmdb "storage.wiredTiger.engineConfig.maxCacheOverflowFileSizeGB" [ "wiredTigerMaxCacheOverflowFileSizeGB" ] Number;
    idle stores_with_lmdb "storage.wiredTiger.engineConfig.configString" [ "wiredTigerEngineConfigString" ] text;
    idle stores_with_lmdb "storage.wiredTiger.engineConfig.statisticsLogDelaySecs" [ "wiredTigerStatisticsLogDelaySecs" ] Whole;
    idle stores_with_lmdb "storage.wiredTiger.collectionConfig.blockCompressor" [ "wiredTigerCollectionBlockCompressor" ] text;
    idle stores_with_lmdb "storage.wiredTiger.collectionConfig.configString" [ "wiredTigerCollectionConfigString" ] text;
    idle stores_with_lmdb "storage.wiredTiger.indexConfig.prefixCompression" [ "wiredTigerIndexPrefixCompression" ] Flag;
    idle stores_with_lmdb "storage.wiredTiger.indexConfig.configString" [ "wiredTigerIndexConfigString" ] text;
    idle stores_with_lmdb "storage.inMemory.engineConfig.inMemorySizeGB" [ "inMemorySizeGB" ] Number;
    idle stores_with_lmdb "storage.mmapv1.smallFiles" [ "smallfiles" ] Flag;
    idle stores_with_lmdb "storage.mmapv1.preallocDataFiles" [ "noprealloc" ] Flag;
    idle "each database has a directory of its own" "storage.directoryPerDB" [ "directoryperdb" ] Flag;
    idle saves_often "storage.syncPeriodSecs" [ "syncdelay" ] Number;
    idle saves_often "storage.journal.commitIntervalMs" [ "journalCommitInterval" ] Whole;
    idle saves_often "storage.journal.enabled" [] Flag;
    idle "what is read was committed" "replication.enableMajorityReadConcern" [ "enableMajorityReadConcern" ] Flag;
    idle "files of an older Burrow are read as they are" "storage.upgrade" [ "upgrade" ] Flag;
    idle one_server "security.clusterAuthMode" [ "clusterAuthMode" ] text;
    idle one_server "security.clusterIpSourceAllowlist" [ "clusterIpSourceAllowlist" ] text;
    idle one_server "net.tls.clusterFile" [ "tlsClusterFile"; "sslClusterFile" ] text;
    idle one_server "net.tls.clusterPassword" [ "tlsClusterPassword"; "sslClusterPassword" ] text;
    idle one_server "net.tls.allowInvalidHostnames" [ "tlsAllowInvalidHostnames"; "sslAllowInvalidHostnames" ] Flag;
    idle uncompressed "net.compression.compressors" [ "networkMessageCompressors" ] text;
    idle "connections are taken as they come" "net.listenBacklog" [ "listenBacklog" ] Whole;
    idle about_mongod "operationProfiling.defaultSlowInProgMS" [ "defaultSlowInProgMS" ] Whole;
    idle about_mongod "operationProfiling.slowTaskWaitTimeProfilingMs" [ "slowTaskWaitTimeProfilingMs" ] Whole;
    idle about_mongod "systemLog.traceAllExceptions" [] Flag;
    idle about_mongod "net.tls.logVersions" [ "tlsLogVersions"; "sslLogVersions" ] text;
    idle about_mongod "cpu" [ "cpu" ] Flag ]

(* ---- what would not be what was asked for ---------------------------------------------------------------------- *)

let not_sharded = "Burrow is one server, and cannot be part of a sharded cluster"
let one_port = "Burrow has one port for all"

let not_here =
  [ refused not_sharded "sharding.clusterRole" [] text;
    refused not_sharded "sharding.maintenanceMode" [ "maintenanceMode" ] text;
    refused not_sharded "replicaSetConfigShardMaintenanceMode" [ "replicaSetConfigShardMaintenanceMode" ] Flag;
    refused "Burrow does not refuse queries for which there is no index" "notablescan" [ "notablescan" ] Flag;
    refused "Burrow writes its log to a file or to the standard output" "systemLog.syslogFacility" [ "syslogFacility" ] text;
    refused "Burrow cannot let clients in who failed to log in" "security.transitionToAuth" [ "transitionToAuth" ] Flag;
    refused "Burrow does not read a key that is locked with a password" "net.tls.certificateKeyFilePassword"
      [ "tlsCertificateKeyFilePassword"; "sslPEMKeyPassword" ] text;
    refused "Burrow does not know which certificates were revoked" "net.tls.CRLFile" [ "tlsCRLFile"; "sslCRLFile" ] text;
    refused "Burrow reads its certificate from a file" "net.tls.certificateSelector" [ "tlsCertificateSelector"; "sslCertificateSelector" ] text;
    refused "Burrow's TLS is not certified" "net.tls.FIPSMode" [ "tlsFIPSMode"; "sslFIPSMode" ] Flag;
    refused one_port "net.priorityPort" [ "priorityPort" ] Whole; refused one_port "net.secondaryPort" [ "secondaryPort" ] Whole;
    refused one_port "net.proxyPort" [ "proxyPort" ] Whole;
    refused one_port "net.unixDomainSocket.proxyPathPrefix" [ "proxyUnixSocketPrefix" ] text;
    refused "Burrow has no extensions" "extensions.load" [ "loadExtensions" ] text;
    refused "there is nothing to repair: a file that was not closed is as good as one that was" "storage.repair" [ "repair" ] Flag;
    refused "run the command validate instead" "validate" [ "validate" ] Flag;
    refused "Burrow does not start from the files of a MongoDB: use mongorestore" "storage.restore" [ "restore" ] Flag;
    refused "Burrow does not read what a program prints or a server sends" "configExpand" [ "configExpand" ] text ]

let all = general @ network @ encryption @ logging @ without_effect @ not_here

(* ---- what is given for one ------------------------------------------------------------------------------- *)

exception Wrong of string

let wrong fmt = Printf.ksprintf (fun why -> raise (Wrong why)) fmt

let value t ~shown text : Bson.t =
  let number kind = function
    | Some v -> v
    | None -> wrong "Error parsing option \"%s\" as %s: %s" shown kind (if text = "" then "No digits" else "Did not consume whole string.")
  in
  let digits = if text <> "" && (text.[0] = '-' || text.[0] = '+') then String.sub text 1 (String.length text - 1) else text in
  let decimal = digits <> "" && String.for_all (fun c -> c >= '0' && c <= '9') digits in
  match t.kind with
  | Text _ -> String text
  | Flag -> (
    match text with "true" -> Bool true | "false" -> Bool false | _ -> wrong "Expected boolean switch but found string: %s for option: %s" text shown)
  | Whole -> number "int" (if decimal then Option.map (fun n -> Bson.Int n) (int_of_string_opt text) else None)
  | Octal -> number "int" (if decimal then Option.map (fun n -> Bson.Int n) (int_of_string_opt ("0o" ^ text)) else None)
  | Number -> number "double" (Option.map (fun f -> Bson.Float f) (float_of_string_opt text))
  | Mode -> (
    match text with
    | "0" | "off" -> String "off"
    | "1" | "slowOp" -> String "slowOp"
    | "2" | "all" -> String "all"
    | _ -> wrong "Bad value for profile: %s. Supported modes are: (0=off|1=slowOp|2=all)" text)

(* ---- finding them ------------------------------------------------------------------------------------------------ *)

let%test "every option says what it does, or why not" =
  List.for_all (fun o -> match o.use with Used -> o.help <> "" | Idle why | Refused why -> why <> "") all

let by_name name = List.find_opt (fun t -> List.mem name t.names) all

(* the names that these had until TLS was called that *)
let older = [ ("net.ssl.", "net.tls."); ("PEMKeyFile", "certificateKeyFile"); ("PEMKeyPassword", "certificateKeyFilePassword") ]

let by_key key =
  let replace key (old, name) =
    match String.length key - String.length old with
    | n when n >= 0 && String.starts_with ~prefix:old key -> name ^ String.sub key (String.length old) n
    | n when n >= 0 && String.ends_with ~suffix:old key && String.starts_with ~prefix:"net.tls." key -> String.sub key 0 n ^ name
    | _ -> key
  in
  let key = List.fold_left replace key older in
  List.find_opt (fun t -> t.key = key) all

(* ---- short for something else -------------------------------------------------------------------------------------- *)

let short_for = function
  | "auth" -> Some ("security.authorization", Bson.String "enabled")
  | "noauth" -> Some ("security.authorization", String "disabled")
  | "nounixsocket" -> Some ("net.unixDomainSocket.enabled", Bool false)
  | "noscripting" -> Some ("security.javascriptEnabled", Bool false)
  | "memory" -> Some ("storage.engine", String "inMemory")
  | "journal" -> Some ("storage.journal.enabled", Bool true)
  | "nojournal" -> Some ("storage.journal.enabled", Bool false)
  | "syslog" -> Some ("systemLog.destination", String "syslog")
  | "configsvr" -> Some ("sharding.clusterRole", String "configsvr")
  | "shardsvr" -> Some ("sharding.clusterRole", String "shardsvr")
  | "tlsOnNormalPorts" | "sslOnNormalPorts" -> Some ("net.tls.mode", String "requireTLS")
  | _ -> None

(* ---- what --help says ---------------------------------------------------------------------------------------------------- *)

let column = 34

(* What does not fit in front of the column has a line for itself. *)
let line (option, help) =
  let option = "  " ^ option in
  if String.length option < column - 1 then Printf.sprintf "%-*s%s" column option help else Printf.sprintf "%s\n%*s%s" option column "" help

let shown t =
  let argument = match t.kind with Flag -> "" | Whole | Octal | Number -> " N" | Mode -> " MODE" | Text word -> " " ^ word in
  match t.names with [] -> None | name :: _ -> Some ("--" ^ name ^ argument, t.help)

let help =
  let section title ?(first = []) ?(last = []) options = String.concat "\n" (title :: List.map line (first @ List.filter_map shown options @ last)) in
  let data, others = List.partition (fun t -> t.key = "storage.dbPath") general in
  String.concat "\n\n"
    [ section "Options:" others
        ~first:
          (List.filter_map shown data
          @ [ ("--memory", "keeps nothing after its end; until then it is among the temporary files"); ("--auth, --noauth", "whether everybody has to log in");
              ("-f, --config FILE", "a configuration file as mongod has it, in YAML") ])
        ~last:
          [ ("--setParameter NAME=VALUE", "as mongod does, for the parameters that Burrow has"); ("--shutdown", "ends the server that has the directory of --dbpath");
            ("--version, -h, --help", "say so, and end") ];
      section "Network:" network ~last:[ ("--nounixsocket", "without a socket in the file system") ]; section "Encryption:" encryption;
      section "Log:" logging ~last:[ ("-v to -vvvvv", "with every command, however long it took") ];
      "Other options of mongod are taken where they make no difference, which the log says, and refused where they would." ]
