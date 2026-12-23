open Bson

type t = { root : (string * string) option; scripts : string list; database : string }

exception Failed of int * string

let failed code fmt = Printf.ksprintf (fun why -> raise (Failed (code, why))) fmt
let say fmt = Printf.printf (fmt ^^ "\n%!")

(* ---- the first user ------------------------------------------------------------------------------------ *)

let create_root ~net address (name, password) =
  Eio.Switch.run @@ fun sw ->
  let client = Burrow_server.Client.connect ~sw ~net address in
  let role = Document [ ("role", String "root"); ("db", String "admin") ] in
  match Burrow_server.Client.run client ~db:"admin" [ ("createUser", String name); ("pwd", String password); ("roles", Array [ role ]) ] with
  | _ -> ()
  | exception Query.Refused.Refused (_, why) -> failed 1 "the user %s cannot be created: %s" name why

(* ---- scripts ---------------------------------------------------------------------------------------------- *)

let there_is program =
  let in_ directory = match Unix.access (Filename.concat directory program) [ X_OK ] with () -> true | exception Unix.Unix_error _ -> false in
  List.exists in_ (String.split_on_char ':' (Option.value ~default:"" (Sys.getenv_opt "PATH")))

(* The scripts for a shell find how to call mongosh in ${mongo[@]}, as they do in the image mongo, if the shell can have that. *)
let command t script ~port =
  let mongosh = [ "mongosh"; "--host"; "127.0.0.1"; "--port"; string_of_int port; "--quiet" ] in
  match Filename.extension script with
  | ".js" -> Some (mongosh @ [ t.database; script ])
  | ".sh" when there_is "bash" -> Some ([ "bash"; "-Eeuo"; "pipefail"; "-c"; {|mongo=("${@:2}"); . "$1"|}; "bash"; script ] @ mongosh)
  | ".sh" -> Some [ "sh"; "-eu"; "-c"; {|. "$1"|}; "sh"; script ]
  | _ -> None

let rec wait pid = match Unix.waitpid [ WNOHANG ] pid with 0, _ -> Eio_unix.sleep 0.02; wait pid | _, status -> status

let run_command command =
  let argv = Array.of_list command in
  let pid = Unix.create_process argv.(0) argv Unix.stdin Unix.stdout Unix.stderr in
  match wait pid with
  | WEXITED code -> code
  | WSIGNALED _ | WSTOPPED _ -> 1
  | exception e -> Unix.kill pid Sys.sigterm; raise e

let run_script t script ~port =
  match command t script ~port with
  | None -> say "burrow: ignoring %s" script
  | Some command ->
    let program = List.hd command in
    if not (there_is program) then failed 1 "%s has to be run with %s, which is not here. Burrow's README names the image that has it" script program;
    say "burrow: running %s" script;
    let code = run_command command in
    if code <> 0 then failed code "%s ended with %d" script code

(* ---- all of it ----------------------------------------------------------------------------------------------- *)

let serve t log (settings : Settings.t) databases ~net =
  Eio.Switch.run @@ fun sw ->
  let server = Burrow_server.make ~sw ~on_event:(Events.log log) ~slow_ms:settings.slow_ms databases in
  let port = Listening.start log server ~net { settings with hosts = [ "127.0.0.1" ]; socket = None; tls = None } in
  Option.iter (create_root ~net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))) t.root;
  List.iter (run_script t ~port) t.scripts;
  Burrow_server.finish server

let run t log settings databases ~directory ~net =
  let names () = Burrow.Databases.names databases and begun = Filename.concat directory "first-start" in
  if Sys.file_exists begun then List.iter (fun name -> Data.remove (Filename.concat directory name)) (names ());
  if names () = [] && (t.root <> None || t.scripts <> []) then begin
    Out_channel.with_open_bin begun ignore;
    serve t log settings databases ~net;
    Sys.remove begun;
    say "\nMongoDB init process complete; ready for start up.\n"
  end
