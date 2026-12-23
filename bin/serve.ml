open Bson

(* the exit codes of mongod, by which scripts and libraries know what is wrong *)
let well = 0
let wrong_setting = 1
let no_address = 48
let no_data = 100
let unexpected = 14

(* ---- what it says of itself ------------------------------------------------------------------------------- *)

let control ?severity ?startup log id message fields = Log.say log ?severity ?startup "CONTROL" id ~context:"initandlisten" message fields

let build =
  Document
    [ ("version", String Burrow_server.version); ("gitVersion", String "burrow"); ("modules", Array [ String "burrow" ]); ("allocator", String "ocaml");
      ("burrow", String Version.text); ("environment", Document [ ("target_arch", String Version.architecture) ]) ]

let introduce log (settings : Settings.t) data =
  control log 4615611 "MongoDB starting"
    [ ("pid", Int (Unix.getpid ())); ("port", Int settings.port); ("dbPath", String (Data.path data)); ("architecture", String "64-bit"); ("host", String (Unix.gethostname ())) ];
  control log 23403 "Build Info" [ ("buildInfo", build) ];
  control log 21951 "Options set by command line" [ ("options", settings.given) ]

let is_of_this_machine host = host = "::1" || host.[0] = '/' || String.starts_with ~prefix:"127." host

let warn log (settings : Settings.t) data =
  let warn id message = control log ~severity:Warning ~startup:true id message [] in
  if Data.was_in_use data then
    control log ~severity:Warning 22271 "Detected unclean shutdown - Lock file is not empty" [ ("why", String "the server before this one was killed; nothing that it had answered is lost") ];
  if not settings.login_needed then warn 22120 "Access control is not enabled for the database. Read and write access to data and configuration is unrestricted";
  if Unix.geteuid () = 0 then warn 22138 "You are running this process as the root user, which is not recommended";
  if List.for_all is_of_this_machine settings.hosts then
    warn 22140
      "This server is bound to localhost. Remote systems will be unable to connect to this server. Start the server with --bind_ip <address> to specify which IP \
       addresses it should serve responses from, or with --bind_ip_all to bind to all interfaces. If this behavior is desired, start the server with --bind_ip \
       127.0.0.1 to disable this warning";
  List.iter (fun (option, why) -> control log 1 "An option that makes no difference to Burrow" [ ("option", String option); ("why", String why) ]) settings.without_effect

(* ---- what it needs ------------------------------------------------------------------------------------------- *)

let system_refuses code what f =
  try f () with
  | Sys_error why -> raise (Settings.Refused (code, what ^ ": " ^ why))
  | Unix.Unix_error (e, _, file) -> raise (Settings.Refused (code, Printf.sprintf "%s: %s: %s" what file (Unix.error_message e)))

(* A key is for other members of the set, of which there are none. But if it is not there, someone wants to know. *)
let check_key file = system_refuses 30 "Error reading the key" (fun () -> Unix.access file [ R_OK ])
let check_place (directory, _) = if not (Sys.file_exists directory && Sys.is_directory directory) then raise (Settings.Refused (2, directory ^ " must be a directory"))

let write_pid file =
  system_refuses 38 "Failed to write the process id" (fun () ->
      Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_trunc ] 0o644 file (fun out -> Printf.fprintf out "%d\n" (Unix.getpid ())))

let set log server (name, value) =
  match Burrow_server.set_parameter server name value with
  | true -> ()
  | false -> control log 3 "A parameter that Burrow does not have" [ ("parameter", String name); ("value", String value) ]
  | exception Query.Refused.Refused (code, why) -> raise (Settings.Refused (code, Printf.sprintf "Bad value for parameter \"%s\": %s" name why))

(* ---- from the beginning to the end ------------------------------------------------------------------------------- *)

let rotate log settings data =
  control log 23166 "Log rotation initiated" [];
  Log.rotate log;
  introduce log settings data

let serve log (settings : Settings.t) data ~arguments ~ready =
  let told = Told.make () in
  told.at_once <- (fun () -> Data.abandon data);
  Told.listen told;
  Option.iter Burrow_system.look_in settings.time_zones;
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let databases = Burrow.Databases.at ~sw ~durability:(if settings.directory = None then No_sync else Relaxed) (Data.path data) in
  let program =
    { Burrow_server.Program.arguments = Document [ ("argv", Array (List.map (fun a -> String a) arguments)); ("parsed", settings.given) ]; log = Log.recent log;
      rotate_log = (fun () -> rotate log settings data); finish = (fun () -> Told.finish told) }
  in
  let server =
    Burrow_server.make ~sw ~login_needed:settings.login_needed ?replica_set:(Option.map (Burrow_server.replica_set ~begun:false) settings.replica_set)
      ~max_connections:settings.most_connections ~on_event:(Events.log log) ~slow_ms:settings.slow_ms ~program databases
  in
  List.iter (set log server) settings.parameters;
  (match Burrow_server.configuration server with
   | Some configuration -> Replication.in_use log ~context:"initandlisten" ~first:true configuration
   | None -> if settings.replica_set <> None then Replication.none log);
  Listening.start log server ~net:(Eio.Stdenv.net env) settings;
  Option.iter write_pid settings.pid_file;
  control log 8423403 "mongod startup complete" [];
  ready ();
  let by = Told.wait told ~rotate:program.rotate_log in
  Option.iter (fun (name, number) -> control log 23377 "Received signal" [ ("signal", Int number); ("error", String name) ]) by;
  control log 8314100 "Shutdown: Closing listener sockets" [];
  Burrow_server.finish server

let ends log ?(severity = Log.Error) code id message fields = control log ~severity id message fields; code
let error (code, why) = [ ("error", Document [ ("code", Int code); ("codeName", String (Burrow_server.error_name code)); ("errmsg", String why) ]) ]
let refuse log (code, why) = ends log ~severity:Fatal wrong_setting 20574 "Error during global initialization" (error (code, why))

let run_with log (settings : Settings.t) ~arguments ~ready =
  match
    Option.iter check_key settings.key_file;
    Option.iter check_place settings.socket;
    let data = match settings.directory with Some path -> Data.open_ path | None -> Data.temporary () in
    introduce log settings data;
    warn log settings data;
    Fun.protect ~finally:(fun () -> Data.close data) (fun () -> serve log settings data ~arguments ~ready)
  with
  | () -> control log 20565 "Now exiting" []; control log 8423404 "mongod shutdown complete" []; ends log ~severity:Info well 23138 "Shutting down" [ ("exitCode", Int well) ]
  | exception Settings.Refused (code, why) -> refuse log (code, why)
  | exception Data.Unusable why -> ends log no_data 20557 "DBException in initAndListen, terminating" [ ("error", String why) ]
  | exception Listening.Impossible why -> ends log no_address 20568 "Error setting up transport layer" (error (9001, why))
  | exception e -> ends log ~severity:Fatal unexpected 4 "Burrow cannot go on" [ ("error", String (Printexc.to_string e)) ]

let run (settings : Settings.t) ~arguments ~ready =
  match Log.make settings.log with
  | log -> run_with log settings ~arguments ~ready
  | exception Unix.Unix_error (e, _, file) -> raise (Settings.Refused (38, Printf.sprintf "Can't initialize rotatable log file :: caused by :: Failed to open %s: %s" file (Unix.error_message e)))
