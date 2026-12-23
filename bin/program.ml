external raise_open_files : unit -> int = "burrow_raise_open_files"

let wrong_options = 2
let say fmt = Printf.printf (fmt ^^ "\n%!")

let help =
  "Burrow, a database that speaks MongoDB's protocol, as a program of its own.\n\n\
   Usage:\n\
  \  burrow [options]              serves the databases of a directory, with the options of mongod\n\
  \  burrow ping [options]         says whether the server with these options answers\n\
  \  burrow container [options]    does what the image mongo does with its environment, and serves\n\n"
  ^ Options.help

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

let version = Printf.sprintf "db version v%s\nBuild Info: %s" Burrow_server.version (indented 0 (Ejson.to_relaxed_json Serve.build))

(* ---- ending another one ------------------------------------------------------------------------------ *)

let rec await_end path = if Data.server path <> None then begin Unix.sleepf 0.05; await_end path end

let end_server (settings : Settings.t) =
  let path = Option.value ~default:"" settings.directory in
  match Data.server path with
  | None -> say "There doesn't seem to be a server running with dbpath: %s" path; 1
  | Some pid ->
    say "killing process with pid: %d" pid;
    Unix.kill pid Sys.sigterm;
    await_end path;
    0

(* ---- what is asked for --------------------------------------------------------------------------------- *)

let refuse (code, why) = Serve.refuse (Log.make Settings.usual_log) (code, why)

let serve ~arguments settings =
  ignore (raise_open_files ());
  let run ~ready = try Serve.run settings ~arguments ~ready with Settings.Refused (code, why) -> refuse (code, why) in
  if settings.fork then Background.run run else run ~ready:ignore

let with_settings args f =
  let complain why = prerr_endline why; prerr_endline "try 'burrow --help' for more information"; wrong_options in
  match Command_line.parse args with
  | exception Options.Wrong why -> complain why
  | exception Command_line.Invalid_command word -> say "Invalid command: %s\n%s" word help; 1
  | { action = Show_help; _ } -> say "%s" help; 0
  | { action = Show_version; _ } -> say "%s" version; 0
  | line -> (
    match Settings.of_command_line line with
    | settings -> f line.action settings
    | exception Options.Wrong why -> complain why
    | exception Settings.Refused (code, why) -> refuse (code, why))

let main = function
  | "ping" :: args -> with_settings args (fun _ settings -> Ping.run settings)
  | "container" :: args -> Container.run args ~serve:(fun args ~first -> with_settings args (fun _ settings -> ignore first; serve ~arguments:("burrow" :: args) settings))
  | args -> with_settings args (fun action settings -> if action = Command_line.End_server then end_server settings else serve ~arguments:("burrow" :: args) settings)
