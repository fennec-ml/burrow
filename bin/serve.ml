open Bson

(* the exit codes of mongod, by which scripts and libraries know what is wrong *)
let well = 0
let wrong_setting = 1
let no_address = 48
let no_data = 100
let unexpected = 14

(* ---- what it says of itself ------------------------------------------------------------------------------- *)

let control ?severity ?startup log id message fields = Log.say log ?severity ?startup "CONTROL" id ~context:"initandlisten" message fields
let tell log what = Log.tell log ("burrow: " ^ what)

let build =
  Document
    [ ("version", String Burrow_server.version); ("gitVersion", String "burrow"); ("modules", Array [ String "burrow" ]); ("allocator", String "ocaml");
      ("burrow", String Version.text); ("environment", Document [ ("target_arch", String Version.architecture) ]) ]

let introduce log (settings : Settings.t) data =
  control log 4615611 "MongoDB starting"
    [ ("pid", Int (Unix.getpid ())); ("port", Int settings.port); ("dbPath", String (Data.path data)); ("architecture", String "64-bit");
      ("host", String (Unix.gethostname ())) ];
  control log 23403 "Build Info" [ ("buildInfo", build) ];
  control log 21951 "Options set by command line" [ ("options", settings.given) ]

let is_of_this_machine host = host = "::1" || host.[0] = '/' || String.starts_with ~prefix:"127." host

let has_users databases =
  let in_ admin = Option.map (fun users -> Burrow.Engine.count admin users (Document []) > 0) (Burrow.Engine.collection_opt admin "system.users") in
  match Option.bind (Burrow.Databases.find databases "admin") in_ with has -> has = Some true | exception Query.Refused.Refused _ -> true

(* what somebody has to know who starts it on a terminal *)
let welcome (settings : Settings.t) data databases ~port ~is_begun =
  let host = match settings.hosts with [] | ("0.0.0.0" | "::") :: _ -> "127.0.0.1" | host :: _ -> if String.contains host ':' then "[" ^ host ^ "]" else host in
  let address =
    match settings.tls with
    | None -> Printf.sprintf "mongodb://%s:%d" host port
    | Some tls -> let host, more = Certificates.address tls ~host in Printf.sprintf "\"mongodb://%s:%d/?tls=true%s\"" host port more
  in
  let where =
    if settings.directory = None then "Its data is in memory, and gone when it ends." else Printf.sprintf "Its data is in %s." (Unix.realpath (Data.path data))
  in
  let who =
    match (List.for_all is_of_this_machine settings.hosts, settings.login_needed) with
    | true, false -> "Only programs on this machine reach it, and they may do everything: --bind_ip and --auth change that."
    | true, true -> "Only programs on this machine reach it, and they have to log in."
    | false, false -> "Whoever reaches it may do everything: --auth changes that."
    | false, true -> "Whoever reaches it has to log in."
  in
  let first_user =
    if (not settings.login_needed) || has_users databases then []
    else
      [ "There is no user yet. The first one is made on this machine, in mongosh:\n";
        "  use admin\n  db.createUser({ user: \"root\", pwd: passwordPrompt(), roles: [\"root\"] })\n" ]
  in
  let set =
    match settings.replica_set with
    | Some name when not is_begun -> [ Printf.sprintf "Clients see the replica set %s. For rs.status() and local.oplog.rs, say rs.initiate() in mongosh, once." name ]
    | _ -> []
  in
  String.concat "\n"
    ([ Printf.sprintf "Burrow %s, in the place of a MongoDB %s:\n\n  mongosh %s\n" Version.text Burrow_server.version address; where; who ]
    @ first_user @ set @ [ "Ctrl-C ends it.\n" ])

let warn log (settings : Settings.t) data =
  let warn id message = control log ~severity:Warning ~startup:true id message [] in
  if Data.was_in_use data then
    control log ~severity:Warning 22271 "Detected unclean shutdown - Lock file is not empty"
      [ ("why", String "the server before this one was killed. Nothing that it had answered is lost, but for the last tenth of a second if the whole machine \
                        went down") ];
  if not settings.login_needed then warn 22120 "Access control is not enabled for the database. Read and write access to data and configuration is unrestricted";
  if Unix.geteuid () = 0 then warn 22138 "You are running this process as the root user, which is not recommended";
  if List.for_all is_of_this_machine settings.hosts then
    warn 22140
      "This server is bound to localhost. Remote systems will be unable to connect to this server. Start the server with --bind_ip <address> to specify which IP \
       addresses it should serve responses from, or with --bind_ip_all to bind to all interfaces. If this behavior is desired, start the server with --bind_ip \
       127.0.0.1 to disable this warning";
  let taken (option, why) = control log 1 "An option that makes no difference to Burrow" [ ("option", String option); ("why", String why) ] in
  List.iter taken settings.without_effect

(* ---- what it needs ------------------------------------------------------------------------------------------- *)

let system_refuses code what f =
  try f () with
  | Sys_error why -> raise (Settings.Refused (code, what ^ ": " ^ why))
  | Unix.Unix_error (e, _, file) -> raise (Settings.Refused (code, Printf.sprintf "%s: %s: %s" what file (Unix.error_message e)))

(* A key is for other members of the set, of which there are none. But if it is not there, someone wants to know. *)
let check_key file = system_refuses 30 "Error reading the key" (fun () -> Unix.access file [ R_OK ])
let check_place (directory, _) =
  if not (Sys.file_exists directory && Sys.is_directory directory) then raise (Settings.Refused (2, directory ^ " must be a directory"))

let write_pid file =
  system_refuses 38 "Failed to write the process id" (fun () ->
      Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_trunc ] 0o644 file (fun out -> Printf.fprintf out "%d\n" (Unix.getpid ())))

let set log server (name, value) =
  match Burrow_server.set_parameter server name value with
  | true -> ()
  | false -> control log 3 "A parameter that Burrow does not have" [ ("parameter", String name); ("value", String value) ]
  | exception Query.Refused.Refused (code, why) -> raise (Settings.Refused (code, why))

(* ---- from the beginning to the end ------------------------------------------------------------------------------- *)

let rotate log settings data =
  control log 23166 "Log rotation initiated" [];
  Log.rotate log;
  introduce log settings data

let ended log by = Option.iter (fun (name, number) -> control log 23377 "Received signal" [ ("signal", Int number); ("error", String name) ]) by

let serve log (settings : Settings.t) data databases told ~arguments ~ready ~sw ~net =
  let program =
    { Burrow_server.Program.arguments = Document [ ("argv", Array (List.map (fun a -> String a) arguments)); ("parsed", settings.given) ]; log = Log.recent log;
      rotate_log = (fun () -> rotate log settings data); finish = (fun () -> Told.finish told) }
  in
  let server =
    Burrow_server.make ~sw ~login_needed:settings.login_needed ?replica_set:(Option.map (Burrow_server.replica_set ~begun:false) settings.replica_set)
      ?log:settings.changes ~max_connections:settings.most_connections ~test_commands:settings.test_commands ~on_event:(Events.log log)
      ~slow_ms:settings.slow_ms ~profiling:settings.profiling ~program databases
  in
  List.iter (set log server) settings.parameters;
  (match Burrow_server.configuration server with
   | Some configuration -> Replication.in_use log ~context:"initandlisten" ~first:true configuration
   | None -> if settings.replica_set <> None then Replication.none log);
  let port = Listening.start log server ~net settings in
  ignore (Log.tell log (welcome settings data databases ~port ~is_begun:(Burrow_server.configuration server <> None)) : bool);
  Option.iter write_pid settings.pid_file;
  control log 8423403 "mongod startup complete" [];
  ready ();
  ended log (Told.wait told ~rotate:program.rotate_log);
  control log 8314100 "Shutdown: Closing listener sockets" [];
  Burrow_server.finish server

(* So many words are room for a part of ten thousand documents, which then need not be moved about before they are sent: a quarter less work. *)
let young = 512 * 1024

let live log (settings : Settings.t) data ~arguments ~first ~ready =
  Gc.set { (Gc.get ()) with minor_heap_size = young };
  let told = Told.make () in
  told.at_once <- (fun () -> Data.abandon data);
  Told.listen told;
  Option.iter Burrow_system.look_in settings.time_zones;
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env and directory = Data.path data in
  let databases = Burrow.Databases.at ~sw ~durability:(if settings.directory = None then No_sync else Relaxed) directory in
  let begin_ first = First_start.run first log settings databases ~directory ~net in
  let end_ = Eio.Fiber.first (fun () -> Option.iter begin_ first; None) (fun () -> Some (Told.wait told ~rotate:(fun () -> rotate log settings data))) in
  match end_ with Some by -> ended log by | None -> serve log settings data databases told ~arguments ~ready ~sw ~net

let ends log ?(severity = Log.Error) code id message ~why fields =
  if not (tell log why) then control log ~severity id message fields;
  code

let error (code, why) = [ ("error", Document [ ("code", Int code); ("codeName", String (Burrow_server.error_name code)); ("errmsg", String why) ]) ]
let refuse log (code, why) = ends log ~severity:Fatal wrong_setting 20574 "Error during global initialization" ~why (error (code, why))

let run_with log (settings : Settings.t) ~arguments ~first ~ready =
  match
    Option.iter check_key settings.key_file;
    Option.iter check_place settings.socket;
    let data = match settings.directory with Some path -> Data.open_ path | None -> Data.temporary () in
    introduce log settings data;
    warn log settings data;
    Fun.protect ~finally:(fun () -> Data.close data) (fun () -> live log settings data ~arguments ~first ~ready)
  with
  | () ->
    control log 20565 "Now exiting" [];
    control log 8423404 "mongod shutdown complete" [];
    let why = if settings.directory = None then "it has ended, and nothing is left of its data" else "it has ended, and everything is on the disk" in
    ends log ~severity:Info well 23138 "Shutting down" ~why [ ("exitCode", Int well) ]
  | exception Settings.Refused (code, why) -> refuse log (code, why)
  | exception Data.Unusable { name; why; plain } ->
    ends log no_data 20557 "DBException in initAndListen, terminating" ~why:plain [ ("error", String (name ^ ": " ^ why)) ]
  | exception First_start.Failed (code, why) -> ends log ~severity:Fatal code 7 "The first start did not come to its end" ~why [ ("error", String why) ]
  | exception Listening.Impossible { said; plain } -> ends log no_address 20568 "Error setting up transport layer" ~why:plain (error (9001, said))
  | exception e -> let why = Printexc.to_string e in ends log ~severity:Fatal unexpected 4 "Burrow cannot go on" ~why [ ("error", String why) ]

let run ?first (settings : Settings.t) ~arguments ~ready =
  match Log.make settings.log with
  | log -> run_with log settings ~arguments ~first ~ready
  | exception Unix.Unix_error (e, _, file) ->
    let why = Printf.sprintf "Can't initialize rotatable log file :: caused by :: Failed to open %s: %s" file (Unix.error_message e) in
    raise (Settings.Refused (38, why))
