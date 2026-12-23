(* What the command line and the configuration file mean. The answers are those of mongod 8.3.3, but for those that begin with Burrow. *)

open Burrow_program

let settings ?file args =
  let config =
    match file with
    | None -> []
    | Some text ->
      let path = Filename.concat (directory ()) "conf" in
      write path text;
      [ "--config"; path ]
  in
  Settings.of_command_line (Command_line.parse (config @ args))

let wrong expected f = check_raises expected (function Options.Wrong why | Command_line.Invalid_command why -> contains expected why | _ -> false) f
let not_so code expected f = check_raises expected (function Settings.Refused (n, why) -> n = code && contains expected why | _ -> false) f
let hosts expected (got : Settings.t) = check_eq "the hosts" ~show:(String.concat " ") ~expected ~got:got.hosts

let%test_unit "the forms of an option" =
  let same what args =
    let got = settings args in
    check_eq (what ^ ": port") ~expected:4000 ~got:got.port;
    check_eq (what ^ ": directory") ~expected:(Some "/d") ~got:got.directory
  in
  same "with a space" [ "--port"; "4000"; "--dbpath"; "/d" ];
  same "with =" [ "--port=4000"; "--dbpath=/d" ];
  let given args = (Command_line.parse args).given in
  check "-vvv" (given [ "-vvv" ] = [ ("systemLog.verbosity", Bson.Int 3) ]);
  check "--verbose" (given [ "--verbose" ] = [ ("systemLog.verbosity", Bson.Int 1) ]);
  check "--verbose=vv" (given [ "--verbose=vv" ] = [ ("systemLog.verbosity", Bson.Int 2) ]);
  check "-f" ((Command_line.parse [ "-f"; "/etc/mongod.conf" ]).config = Some "/etc/mongod.conf");
  check "a parameter" ((settings [ "--setParameter"; "a=1"; "--setParameter"; "b=x=y" ]).parameters = [ ("a", "1"); ("b", "x=y") ]);
  check "help before everything" ((Command_line.parse [ "--version"; "--help"; "--shutdown" ]).action = Show_help)

let%test_unit "what is wrong with one" =
  wrong "unrecognised option '--prot'" (fun () -> settings [ "--prot"; "1" ]);
  wrong "the required argument for option '--port' is missing" (fun () -> settings [ "--port" ]);
  wrong "the required argument for option '--dbpath' is missing" (fun () -> settings [ "--dbpath"; "--auth" ]);
  wrong "Multiple occurrences of option \"--port\"" (fun () -> settings [ "--port"; "1"; "--port"; "2" ]);
  wrong "option '--auth' does not take any arguments" (fun () -> settings [ "--auth=1" ]);
  wrong "Error parsing option \"port\" as int" (fun () -> settings [ "--port"; "27017x" ]);
  wrong "Illegal option assignment: \"ttl\"" (fun () -> settings [ "--setParameter"; "ttl" ]);
  wrong "start" (fun () -> settings [ "start" ]);
  not_so 2 "net.port must be less than or equal to 65535" (fun () -> settings [ "--port"; "70000" ]);
  not_so 2 "--fork has to be used with --logpath" (fun () -> settings [ "--fork" ]);
  not_so 2 "unknown storage engine: rocksdb" (fun () -> settings [ "--storageEngine"; "rocksdb" ]);
  not_so 2 "need to enable TLS" (fun () -> settings [ "--tlsCertificateKeyFile"; "x" ]);
  not_so 2 "need tlsCertificateKeyFile" (fun () -> settings [ "--tlsMode"; "requireTLS" ])

let%test_unit "where it listens" =
  hosts [ "127.0.0.1" ] (settings []);
  hosts [ "127.0.0.1"; "::1" ] (settings [ "--ipv6" ]);
  hosts [ "0.0.0.0" ] (settings [ "--bind_ip_all" ]);
  hosts [ "0.0.0.0"; "::" ] (settings [ "--bind_ip_all"; "--ipv6" ]);
  hosts [ "0.0.0.0" ] (settings [ "--bind_ip"; "*" ]);
  hosts [ "127.0.0.1"; "db.example" ] (settings [ "--bind_ip"; "localhost,db.example, 127.0.0.1" ]);
  check "and in the file system" ((settings []).socket = Some ("/tmp", 0o700));
  check "elsewhere" ((settings [ "--unixSocketPrefix"; "/run"; "--filePermissions"; "0777" ]).socket = Some ("/run", 0o777));
  check "or not" ((settings [ "--nounixsocket" ]).socket = None)

let%test_unit "in memory, and who has to log in" =
  check "/data/db" ((settings []).directory = Some "/data/db");
  check "in memory" ((settings [ "--memory" ]).directory = None);
  check "the storage engine of MongoDB for that" ((settings [ "--storageEngine"; "inMemory"; "--dbpath"; "/d" ]).directory = None);
  check "everybody" (not (settings []).login_needed);
  check "--auth" (settings [ "--auth" ]).login_needed;
  check "a key file" (settings [ "--keyFile"; "/key" ]).login_needed;
  not_so 2 "security.authorization cannot be both" (fun () -> settings [ "--auth"; "--noauth" ])

let file =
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
  let got = settings ~file [] in
  check "the directory" (got.directory = Some "/var/lib/mongodb");
  check "the port" (got.port = 27018);
  hosts [ "127.0.0.1"; "::1" ] got;
  check "the log" (got.log = { file = Some "/var/log/mongodb/mongod.log"; append = true; reopen = false; utc = false });
  check "login" got.login_needed;
  check "the replica set" (got.replica_set = Some "rs0");
  check "the time zones" (got.time_zones = Some "/usr/share/it's here");
  check "parameters" (got.parameters = [ ("ttlMonitorSleepSecs", "5") ]);
  is "all as it was given" (Bson.Float 0.5) (get "storage.wiredTiger.engineConfig.cacheSizeGB" got.given);
  check "what makes no difference is said" (List.mem_assoc "storage.wiredTiger.engineConfig.cacheSizeGB" got.without_effect);
  check "the command line has the last word" ((settings ~file [ "--port"; "4000" ]).port = 4000);
  check "JSON is YAML" ((settings ~file:{|{"net": {"port": 4000}, "storage": {"dbPath": "/d"}}|} []).port = 4000);
  check "the names that TLS had" ((settings ~file:"net:\n  ssl: {mode: requireSSL, PEMKeyFile: /pem}" []).tls <> None);
  hosts [ "127.0.0.1"; "10.0.0.5" ] (settings ~file:"net:\n  bindIp: localhost,10.0.0.5   # a comma is a part of it" []);
  check "the form of long ago" ((settings ~file:"port = 4000\nauth = true\n" []).port = 4000)

let%test_unit "what is wrong with a file" =
  let wrong_file text expected = wrong expected (fun () -> settings ~file:text []) in
  wrong_file "net:\n  prot: 1" "Unrecognized option: net.prot";
  wrong_file "net:\n  port: many" "Error parsing option \"net.port\" as int";
  wrong_file "net:\n  port: [1, 2]" "net.port";
  wrong_file "net: port: 1" "line 1";
  wrong_file "net:\n    port: 1\n  bindIp: localhost" "line 3";
  wrong_file "security:\n  authorization: yes please\n  authorization: enabled" "security.authorization";
  not_so 2 "security.authorization" (fun () -> settings ~file:"security:\n  authorization: yes" [])

let%test_unit "what would not be what was asked for" =
  let burrow_has_no option args = not_so 72 ("Burrow does not have the option --" ^ option) (fun () -> settings args) in
  burrow_has_no "notablescan" [ "--notablescan" ];
  burrow_has_no "repair" [ "--repair" ];
  burrow_has_no "tlsFIPSMode" [ "--tlsMode"; "requireTLS"; "--tlsCertificateKeyFile"; "x"; "--tlsFIPSMode" ];
  not_so 72 "cannot be part of a sharded cluster" (fun () -> settings [ "--shardsvr" ]);
  check "every option says what it does, or why not"
    (List.for_all (fun (o : Options.t) -> match o.use with Used -> o.help <> "" | Idle why | Refused why -> why <> "") Options.all)

let () = exit (run ())
