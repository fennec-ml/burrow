module Names = Map.Make (String)

(* What there was in the directory, when that had changed last, and how long this is good. *)
type found = { changed : float; until : float; all : (string * Engine.t) list }

type t = {
  sw : Eio.Switch.t;
  dir : string;
  durability : Store.durability;
  asked : Engine.t Names.t Atomic.t; (* those that were asked for here *)
  found : found option Atomic.t;
  heed : (Engine.t -> unit) list Atomic.t;
}

(* for whatever happens in any of them, and for when one comes or goes *)
let bell = Bell.make ()
let another = Bell.make ~above:bell ()

let at ~sw ?(durability = Store.Full) dir = { sw; dir; durability; asked = Atomic.make Names.empty; found = Atomic.make None; heed = Atomic.make [] }

(* directories bear these names, and on some disks a name is text and nothing else *)
let valid_name name =
  name <> "" && String.length name <= 63 && String.is_valid_utf_8 name && not (String.exists (fun c -> String.contains "/\\. \"$\000" c) name)

exception Invalid_name of string

let rule = "as in MongoDB it has no dots, slashes, spaces, quotes and dollar signs"
let () = Printexc.register_printer (function Invalid_name name -> Some (Printf.sprintf "%S is no name for a database: %s" name rule) | _ -> None)

let path t name = if valid_name name then Filename.concat t.dir name else raise (Invalid_name name)

(* An endpoint asks with every command, which is not to cost it a look at the disk. *)
let open_already t name =
  match Names.find_opt name (Atomic.get t.asked) with Some engine when not (Engine.is_closed engine) -> Some engine | _ -> None

let too_many_files = 264
let cannot_be_opened = 38

(* To look into a directory takes a file as well, and this process can have as many open as it may. *)
let entries t =
  match Unix.opendir t.dir with
  | directory ->
    let rec all found = match Unix.readdir directory with name -> all (name :: found) | exception End_of_file -> found in
    Fun.protect ~finally:(fun () -> Unix.closedir directory) (fun () -> all [])
  | exception Unix.Unix_error (ENOENT, _, _) -> []
  | exception Unix.Unix_error (e, _, _) ->
    let code = match e with EMFILE | ENFILE -> too_many_files | _ -> cannot_be_opened in
    Query.Refused.refuse code "%s cannot be read: %s" t.dir (Unix.error_message e)

(* Many a disk takes "Shop" for "shop", and some "strasse" for "straße": what counts is what the directory is called, or a link to it. *)
let is_called t name dir = Filename.basename dir = name || List.mem name (entries t)

let is_there t name =
  valid_name name
  && Sys.file_exists (Filename.concat (path t name) "data.mdb")
  && match Unix.realpath (path t name) with dir -> is_called t name dir | exception Unix.Unix_error (ENOENT, _, _) -> false

let exists t name = Option.is_some (open_already t name) || is_there t name
let opened t = List.filter (fun (_, engine) -> not (Engine.is_closed engine)) (Names.bindings (Atomic.get t.asked))
let names t = List.sort String.compare (List.filter (exists t) (entries t))

(* as in MongoDB there is no "Shop" beside "shop", on whatever disk *)
let differ_in_case a b = a <> b && String.equal (String.lowercase_ascii a) (String.lowercase_ascii b)

let check_new t name =
  let to_the_disk () =
    match Unix.realpath (path t name) with
    | dir -> if is_called t name dir then None else Some (Filename.basename dir)
    | exception Unix.Unix_error _ -> None
  in
  let refuse there = Query.Refused.refuse 13297 "db already exists with different case already have: [%s] trying to create [%s]" there name in
  if not (is_there t name) then
    Option.iter refuse (match List.find_opt (differ_in_case name) (names t) with None -> to_the_disk () | there -> there)

(* What this process has open, by the directory. Opening and closing one takes a while in which other fibers run, so no lock can
   be held meanwhile. Who comes then waits for a promise. *)
type state = Open of Engine.t | Changing of unit Eio.Promise.t

let states = Process.once (fun () -> (Mutex.create (), Hashtbl.create 8))
let with_states f = let lock, states = states () in Mutex.protect lock (fun () -> f states)

(* [change] gets what is open there, and says what is open afterwards. *)
let rec alone dir change =
  let changing, over = Eio.Promise.create () in
  let before =
    with_states (fun states ->
        let before = Hashtbl.find_opt states dir in
        (match before with Some (Changing _) -> () | _ -> Hashtbl.replace states dir (Changing changing));
        before)
  in
  let settle engine =
    with_states (fun states ->
        match engine with Some engine when not (Engine.is_closed engine) -> Hashtbl.replace states dir (Open engine) | _ -> Hashtbl.remove states dir);
    Eio.Promise.resolve over ()
  in
  match before with
  | Some (Changing other) -> Waiting.await other; alone dir change
  | None | Some (Open _) -> (
    let engine = match before with Some (Open engine) when not (Engine.is_closed engine) -> Some engine | _ -> None in
    match change engine with after -> settle after; after | exception e -> settle engine; raise e)

let rec change_heed t f = let before = Atomic.get t.heed in if not (Atomic.compare_and_set t.heed before (f before)) then change_heed t f

let whenever_opened t f =
  let f engine = f engine in
  change_heed t (List.cons f);
  fun () -> change_heed t (List.filter (( != ) f))

let rec remember t name engine =
  let asked = Atomic.get t.asked in
  if not (Atomic.compare_and_set t.asked asked (Names.update name (fun _ -> engine) asked)) then remember t name engine

let change t name dir f =
  let engine = alone dir f in
  remember t name engine;
  Bell.ring another;
  engine

(* damaged, written by another version, or not ours to read or to make; or this process has as many files open as it may *)
let to_open name f =
  let refuse ?(code = cannot_be_opened) why = Query.Refused.refuse code "the database %s cannot be opened: %s" name why in
  try f () with
  | Burrow_lmdb.Error (n, why) when Store.no_file_to_open n -> refuse ~code:too_many_files why
  | Burrow_lmdb.Error (_, why) | Engine.Other_format why | Sys_error why | Query.Refused.Refused (_, why) -> refuse why
  | Store.Damaged as e -> refuse (Printexc.to_string e)

let directory t name = to_open name (fun () -> Store.directory (path t name))
let open_in t ?log name dir = to_open name (fun () -> Engine.open_ ~sw:t.sw ~name ~durability:t.durability ~above:bell ?log dir)
let to_stay t engine = List.iter (fun f -> f engine) (Atomic.get t.heed); engine

(* the one whose log says what one that is made later has *)
let home = "admin"

let rec get t name =
  match open_already t name with
  | Some engine -> engine
  | None ->
    check_new t name;
    let log = if is_there t name then None else logs t in
    let dir = directory t name in
    Option.get (change t name dir (function None -> Some (to_stay t (open_in t ?log name dir)) | found -> found))

and logs t = if is_there t home then Engine.log (get t home) else None

(* with the directory of a database that is there *)
let at_its_place t name f = match Unix.realpath (path t name) with dir -> change t name dir f | exception Unix.Unix_error (ENOENT, _, _) -> None

let find t name =
  match open_already t name with
  | None when exists t name ->
    at_its_place t name (function None when exists t name -> Some (to_stay t (open_in t name (directory t name))) | found -> found)
  | found -> found

let look_into t name =
  let for_a_moment = function
    | None when exists t name ->
      let engine = open_in t name (directory t name) in
      if Engine.is_at_work engine then Some (to_stay t engine) else begin Engine.close engine; None end
    | found -> found
  in
  if exists t name && Option.is_none (open_already t name) then ignore (at_its_place t name for_a_moment : Engine.t option)

let remove t name =
  match find t name with
  | None -> true
  | Some _ -> Option.is_none (at_its_place t name (function Some engine when Engine.destroy engine -> None | found -> found))

(* ---- all of them ------------------------------------------------------------------------------------------- *)

(* The directory says when something has come or gone. That is believed when it is some seconds ago: its clock is coarse, and the
   file of a database that is just being made comes after its directory. One that cannot be opened is tried again after as long. *)
let some_seconds = 10.

let all t =
  let changed = match Unix.stat t.dir with { st_mtime; _ } -> st_mtime | exception Unix.Unix_error _ -> 0. and now = Unix.gettimeofday () in
  let is_good found = found.changed = changed && now < found.until && not (List.exists (fun (_, engine) -> Engine.is_closed engine) found.all) in
  match Atomic.get t.found with
  | Some found when is_good found -> found.all
  | _ ->
    let until = ref infinity in
    let one name =
      match find t name with
      | found -> Option.map (fun engine -> (name, engine)) found
      | exception ((Query.Refused.Refused (code, _)) as e) when code = too_many_files -> raise e
      | exception (Query.Refused.Refused _ | Store.Full_disk | Store.Disk_failed _) -> until := now +. some_seconds; None
    in
    let all = List.filter_map one (names t) in
    Atomic.set t.found (if now -. changed > some_seconds then Some { changed; until = !until; all } else None);
    all

let keep_logs t ?reach () =
  let keep engine =
    match (reach, Engine.log engine) with
    | None, Some _ -> ()
    | reach, _ -> Engine.keep_log engine (Some (Option.value ~default:Oplog.usual reach))
  in
  keep (get t home);
  List.iter (fun (_, engine) -> keep engine) (all t)

(* Of a database that another process has made nobody tells. *)
let look_again = 1.

(* one may be removed while others are waited for *)
let rec listening all f =
  match all with
  | [] -> f ()
  | (_, engine) :: rest when Engine.is_closed engine -> listening rest f
  | (_, engine) :: rest -> Engine.listening engine (fun () -> listening rest f)

let await t ~seconds look =
  let until = Unix.gettimeofday () +. seconds in
  let rec go () =
    let left = until -. Unix.gettimeofday () in
    match listening (all t) (fun () -> Bell.wait bell ~seconds:(Float.min left look_again) look) with
    | None when left > look_again -> go ()
    | found -> found
  in
  match look () with None when seconds > 0. -> go () | found -> found

let noticing t changed f =
  let same (a, engine) (b, other) = String.equal a b && engine == other in
  let rec watch known =
    let others () = let there = all t in if List.equal same known there then None else Some there in
    match Bell.wait another ~seconds:look_again others with
    | None -> watch known
    | Some there -> changed (); watch there
  in
  let known = all t in
  Eio.Fiber.first f (fun () -> watch known)
