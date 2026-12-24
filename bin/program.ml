external raise_open_files : unit -> unit = "burrow_raise_open_files"

let wrong_options = 2
let say fmt = Printf.printf (fmt ^^ "\n%!")

let help =
  let usage =
    [ ("burrow --dbpath DIR", "serves the databases in this directory, on port 27017 of this machine");
      ("burrow --memory", "the same, and keeps nothing after its end"); ("burrow --dbpath DIR --shutdown", "ends the server that has this directory");
      ("burrow ping [options]", "says whether the server with these options answers");
      ("burrow container [options]", "does what the image mongo does with its environment, and serves") ]
  in
  String.concat "\n\n"
    [ "Burrow, a database that takes the place of a MongoDB server, in one program."; String.concat "\n" (List.map Options.line usage);
      "It has the options of mongod, and its configuration file."; Options.help; "More about it: https://github.com/fennec-ml/burrow" ]

(* JSON as people read it *)
let rec indented depth (v : Json.t) =
  let line depth = "\n" ^ String.make (4 * depth) ' ' in
  let all opening closing = function
    | [] -> opening ^ closing
    | parts -> opening ^ line (depth + 1) ^ String.concat ("," ^ line (depth + 1)) parts ^ line depth ^ closing
  in
  match v with
  | Obj fields -> all "{" "}" (List.map (fun (name, v) -> Json.to_string (String name) ^ ": " ^ indented (depth + 1) v) fields)
  | List vs -> all "[" "]" (List.map (indented (depth + 1)) vs)
  | v -> Json.to_string v

(* programs that start a mongod read the first line *)
let version =
  Printf.sprintf "db version v%s\nBurrow %s, in the place of it\nBuild Info: %s" Burrow_server.version Version.text (indented 0 (Ejson.to_relaxed_json Serve.build))

(* ---- ending another one ------------------------------------------------------------------------------ *)

let rec await ?(looks = max_int) is_so = if looks > 0 && not (is_so ()) then begin Unix.sleepf 0.02; await ~looks:(looks - 1) is_so end
let has_gone pid = match Unix.kill pid 0 with () -> false | exception Unix.Unix_error _ -> true

let end_server (settings : Settings.t) =
  let path = Option.value ~default:"" settings.directory in
  match Data.server path with
  | None -> say "There doesn't seem to be a server running with dbpath: %s" path; 1
  | Some pid ->
    say "killing process with pid: %d" pid;
    Unix.kill pid Sys.sigterm;
    await (fun () -> Data.server path = None);
    (* it has still some last words to say; but where nobody takes away the processes that have ended, they are there for ever *)
    await ~looks:100 (fun () -> has_gone pid);
    0

(* ---- what is asked for --------------------------------------------------------------------------------- *)

let refuse (code, why) = Serve.refuse (Log.make Settings.usual_log) (code, why)

let serve ?first ~arguments (settings : Settings.t) =
  raise_open_files ();
  Burrow_text.install ();
  if settings.javascript then Burrow_javascript.install ();
  Burrow.Elsewhere.use (max 0 (min 8 (Burrow_system.processors () - 1)));
  let run ~ready = try Serve.run ?first settings ~arguments ~ready with Settings.Refused (code, why) -> refuse (code, why) in
  if settings.fork then Background.run run else run ~ready:ignore

let with_settings args f =
  let complain ?(code = wrong_options) why = prerr_endline why; prerr_endline "try 'burrow --help' for more information"; code in
  match Command_line.parse args with
  | exception Options.Wrong why -> complain why
  | exception Command_line.Invalid_command word -> complain ~code:1 ("Invalid command: " ^ word)
  | { action = Show_help; _ } -> say "%s" help; 0
  | { action = Show_version; _ } -> say "%s" version; 0
  | line -> (
    match Settings.of_command_line line with
    | settings -> if line.action = End_server then end_server settings else f settings
    | exception Options.Wrong why -> complain why
    | exception Settings.Refused (code, why) -> refuse (code, why))

let serve_as_container args settings =
  match
    let settings, first = Container.prepare settings in
    Container.step_down settings;
    (settings, first)
  with
  | settings, first -> serve ~first ~arguments:("burrow" :: args) settings
  | exception Container.Wrong why -> prerr_endline why; 1

let main = function
  | "ping" :: args -> with_settings args Ping.run
  | "container" :: args -> (
    match Container.asked args with
    | Serve args -> with_settings args (serve_as_container args)
    | Ping args -> with_settings args Ping.run
    | Program (program, args) -> Container.execute program args)
  | args -> with_settings args (serve ~arguments:("burrow" :: args))
