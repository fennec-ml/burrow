type t = { path : string; lock : Unix.file_descr; temporary : bool; was_in_use : bool }

exception Unusable of { name : string; why : string; plain : string }

let unusable ?plain name fmt = Printf.ksprintf (fun why -> raise (Unusable { name; why; plain = Option.value ~default:why plain })) fmt
let ( / ) = Filename.concat

(* It has the name that it has with mongod, for there are programs that remove it. *)
let lock_name = "mongod.lock"

(* ---- the lock ------------------------------------------------------------------------------------------- *)

(* It holds as long as the process lives, however it ends. What is written in it says who has it, and nothing after an end as it
   should be. *)
let holder fd =
  ignore (Unix.lseek fd 0 SEEK_SET);
  let text = Bytes.create 20 in
  int_of_string_opt (String.trim (Bytes.sub_string text 0 (Unix.read fd text 0 20)))

let lock path =
  let file = path / lock_name in
  let fd =
    try Unix.openfile file [ O_RDWR; O_CREAT; O_CLOEXEC ] 0o600
    with Unix.Unix_error (e, _, _) ->
      unusable "DBPathInUse"
        ~plain:(Printf.sprintf "cannot write to %s: %s. The directory has to belong to the user that burrow runs as" path (Unix.error_message e))
        "Unable to create/open the lock file: %s (%s). Ensure the user executing mongod is the owner of the lock file and has the appropriate permissions." file
        (Unix.error_message e)
  in
  match Unix.lockf fd F_TLOCK 0 with
  | () -> fd
  | exception Unix.Unix_error (e, _, _) ->
    let who = Option.fold ~none:"" ~some:(Printf.sprintf ", process %d") (holder fd) in
    Unix.close fd;
    unusable "DBPathInUse"
      ~plain:(Printf.sprintf "another server has %s%s. burrow --dbpath %s --shutdown ends it" path who (Filename.quote path))
      "Unable to lock the lock file: %s (%s). Another mongod instance is already running on the %s directory" file (Unix.error_message e) path

let hold fd =
  Unix.ftruncate fd 0;
  ignore (Unix.lseek fd 0 SEEK_SET);
  let text = Printf.sprintf "%d\n" (Unix.getpid ()) in
  ignore (Unix.write_substring fd text 0 (String.length text))

(* ---- directories -------------------------------------------------------------------------------------------- *)

let is_directory path = match Unix.stat path with { st_kind = S_DIR; _ } -> true | _ -> false | exception Unix.Unix_error _ -> false

let open_ path =
  if not (is_directory path) then
    unusable "NonExistentPath"
      "there is no directory %s. Create it, name another one with --dbpath (storage.dbPath in a configuration file), or use --memory to keep nothing" path;
  if Sys.file_exists (path / "WiredTiger.wt") then
    unusable "UnsupportedFormat"
      "%s has the files of a MongoDB, which Burrow does not read. Let the MongoDB run there once more, write its data out with mongodump, start Burrow with an empty \
       directory, and read them in with mongorestore."
      path;
  let lock = lock path in
  let was_in_use = holder lock <> None in
  hold lock;
  { path; lock; temporary = false; was_in_use }

let rec remove path =
  match (Unix.lstat path).st_kind with
  | S_DIR -> Array.iter (fun name -> remove (path / name)) (Sys.readdir path); Unix.rmdir path
  | _ -> Unix.unlink path
  | exception Unix.Unix_error (ENOENT, _, _) -> ()

let prefix = "burrow-memory-"

(* What others have left behind that were killed. One that was made just now may be about to be locked. *)
let sweep parent =
  let is_left path =
    match Unix.lstat path with
    | { st_kind = S_DIR; st_uid; st_mtime; _ } when st_uid = Unix.geteuid () && Unix.gettimeofday () -. st_mtime > 60. -> (
      match lock path with fd -> Unix.close fd; true | exception Unusable _ -> false)
    | _ -> false
    | exception Unix.Unix_error (ENOENT, _, _) -> false
  in
  let names = try Sys.readdir parent with Sys_error _ -> [||] in
  let sweep_one name =
    if String.starts_with ~prefix name && is_left (parent / name) then try remove (parent / name) with Unix.Unix_error _ | Sys_error _ -> ()
  in
  Array.iter sweep_one names

let temporary () =
  let parent = Filename.get_temp_dir_name () in
  sweep parent;
  let path = Filename.temp_dir ~perms:0o700 prefix "" in
  let lock = lock path in
  hold lock;
  { path; lock; temporary = true; was_in_use = false }

let path t = t.path
let was_in_use t = t.was_in_use

let abandon t = if t.temporary then remove t.path

let close t =
  if t.temporary then remove t.path else Unix.ftruncate t.lock 0;
  Unix.close t.lock

(* ---- the server that has it ------------------------------------------------------------------------------------- *)

let server path =
  match Unix.openfile (path / lock_name) [ O_RDWR; O_CLOEXEC ] 0 with
  | exception Unix.Unix_error _ -> None
  | fd ->
    let holder = match Unix.lockf fd F_TEST 0 with () -> None | exception Unix.Unix_error _ -> holder fd in
    Unix.close fd;
    holder
