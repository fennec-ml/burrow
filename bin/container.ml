exception Wrong of string

let wrong fmt = Printf.ksprintf (fun why -> raise (Wrong ("error: " ^ why))) fmt

(* ---- what it is asked for ----------------------------------------------------------------------------- *)

type asked = Serve of string list | Ping of string list | Program of string * string list

let rec asked = function
  | "ping" :: args -> Ping args
  | word :: args when List.mem (Filename.basename word) [ "mongod"; "burrow" ] -> asked args
  | word :: args when not (String.starts_with ~prefix:"-" word) -> Program (word, args)
  | args -> Serve args

let execute program args =
  try Unix.execvp program (Array.of_list (program :: args))
  with Unix.Unix_error (e, _, _) ->
    Printf.eprintf "%s: %s\n" program (Unix.error_message e);
    if e = ENOENT then 127 else 126

(* ---- the environment ------------------------------------------------------------------------------------- *)

let given name = match Sys.getenv_opt name with Some "" | None -> None | given -> given

let read name file =
  match In_channel.with_open_bin file In_channel.input_all with
  | text ->
    let rec last at = if at > 0 && text.[at - 1] = '\n' then last (at - 1) else at in
    String.sub text 0 (last (String.length text))
  | exception Sys_error why -> wrong "%s: %s" name why

(* The scripts are to find it under its own name. *)
let variable name =
  let file = name ^ "_FILE" in
  match (given name, given file) with
  | Some _, Some _ -> wrong "both %s and %s are set (but are exclusive)" name file
  | None, Some path -> let value = read file path in Unix.putenv name value; Some value
  | value, None -> value

let root () =
  match (variable "MONGO_INITDB_ROOT_USERNAME", variable "MONGO_INITDB_ROOT_PASSWORD") with
  | Some name, Some password -> Some (name, password)
  | None, None -> None
  | _ -> wrong "missing 'MONGO_INITDB_ROOT_USERNAME' or 'MONGO_INITDB_ROOT_PASSWORD'\n       both must be specified for a user to be created"

let directory_of_scripts = "/docker-entrypoint-initdb.d"

let scripts () =
  match Sys.readdir directory_of_scripts with
  | names -> List.map (Filename.concat directory_of_scripts) (List.sort String.compare (Array.to_list names))
  | exception Sys_error _ -> []

let prepare (settings : Settings.t) =
  let root = root () and database = Option.value ~default:"test" (variable "MONGO_INITDB_DATABASE") in
  Unix.putenv "MONGO_INITDB_DATABASE" database;
  let hosts = if Settings.is_given settings "net.bindIp" then settings.hosts else Settings.everywhere in
  let login_needed = settings.login_needed || (root <> None && not (Settings.is_given settings "security.authorization")) in
  ({ settings with hosts; login_needed }, { First_start.root; database; scripts = scripts () })

(* ---- the user ------------------------------------------------------------------------------------------------ *)

(* the number of mongodb in the image mongo, to whom volumes that were made for it belong *)
let user = 999

let rec hand_over path =
  match Unix.lstat path with
  | { st_kind; st_uid; _ } ->
    if st_uid <> user && st_kind <> S_LNK then Unix.chown path user user;
    if st_kind = S_DIR then Array.iter (fun name -> hand_over (Filename.concat path name)) (Sys.readdir path)
  | exception Unix.Unix_error (ENOENT, _, _) -> ()

let step_down (settings : Settings.t) =
  if Unix.geteuid () = 0 then
    try
      Option.iter hand_over settings.directory;
      Unix.setgroups [| user |];
      Unix.setgid user;
      Unix.setuid user;
      (* that of root is not for this user, and mongosh writes something there *)
      Unix.putenv "HOME" (Filename.get_temp_dir_name ())
    with Unix.Unix_error (e, _, what) -> wrong "%s cannot be given to the user %d, who the server runs as: %s" what user (Unix.error_message e)
