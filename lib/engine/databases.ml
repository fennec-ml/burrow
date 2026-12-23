module Names = Map.Make (String)

(* What there was in the directory, and when that had changed last. *)
type found = { changed : float; all : (string * Engine.t) list }

type t = {
  sw : Eio.Switch.t;
  dir : string;
  durability : Store.durability;
  asked : Engine.t Names.t Atomic.t; (* those that were asked for here *)
  found : found option Atomic.t;
}

(* What a process has open is the same for all who ask. *)
let lock = Mutex.create ()
let opened : (string, Engine.t) Hashtbl.t = Hashtbl.create 8

(* for whatever happens in any of them *)
let bell = Bell.make ()

let at ~sw ?(durability = Store.Full) dir = { sw; dir; durability; asked = Atomic.make Names.empty; found = Atomic.make None }

let valid_name name =
  name <> "" && String.length name <= 63 && not (String.exists (fun c -> String.contains "/\\. \"$*<>:|?\000" c) name)

exception Invalid_name of string

let path t name = if valid_name name then Filename.concat t.dir name else raise (Invalid_name name)
let is_there t name = valid_name name && Sys.file_exists (Filename.concat (path t name) "data.mdb")

(* ---- one of them ------------------------------------------------------------------------------------------- *)

(* An endpoint asks with every command, which is not to cost it a look at the disk. *)
let open_already t name =
  match Names.find_opt name (Atomic.get t.asked) with Some engine when not (Engine.is_closed engine) -> Some engine | _ -> None

let exists t name = Option.is_some (open_already t name) || is_there t name

let rec note t name engine =
  let asked = Atomic.get t.asked in
  if not (Atomic.compare_and_set t.asked asked (Names.add name engine asked)) then note t name engine

(* with the lock *)
let engine t ?log name =
  let dir = Store.directory (path t name) in
  match Hashtbl.find_opt opened dir with
  | Some engine when not (Engine.is_closed engine) -> engine
  | _ ->
    let engine = Engine.open_ ~sw:t.sw ~durability:t.durability ~above:bell ?log dir in
    Hashtbl.replace opened dir engine;
    engine

(* the one whose log says what one that is made later has *)
let home = "admin"

let open_ t name =
  let engine =
    Mutex.protect lock (fun () ->
        let log = if is_there t name || not (is_there t home) then None else Engine.log (engine t home) in
        engine t ?log name)
  in
  note t name engine;
  Bell.ring bell;
  engine

let get t name = match open_already t name with Some engine -> engine | None -> open_ t name
let find t name = match open_already t name with None when exists t name -> Some (open_ t name) | found -> found

(* ---- all of them ------------------------------------------------------------------------------------------- *)

let names t =
  match Sys.readdir t.dir with
  | entries -> List.sort String.compare (List.filter (exists t) (Array.to_list entries))
  | exception Sys_error _ -> []

(* The directory says when something has come or gone. That is believed when it is some seconds ago: its clock is coarse, and the
   file of a database that is just being made comes after its directory. *)
let some_seconds = 10.

let all t =
  let changed = match Unix.stat t.dir with { st_mtime; _ } -> st_mtime | exception Unix.Unix_error _ -> 0. in
  match Atomic.get t.found with
  | Some found when found.changed = changed && not (List.exists (fun (_, engine) -> Engine.is_closed engine) found.all) -> found.all
  | _ ->
    let all = List.map (fun name -> (name, get t name)) (names t) in
    Atomic.set t.found (if Unix.gettimeofday () -. changed > some_seconds then Some { changed; all } else None);
    all

let keep_logs t ?reach () =
  let keep engine =
    match (reach, Engine.log engine) with
    | None, Some _ -> ()
    | reach, _ -> Engine.keep_log engine (Some (Option.value ~default:Oplog.usual reach))
  in
  List.iter (fun name -> keep (get t name)) (List.sort_uniq String.compare (home :: names t))

let logs t = if is_there t home then Engine.log (get t home) else None

(* Of a database that another process has made nobody tells. *)
let look_again = 1.

let rec listening all f = match all with [] -> f () | (_, engine) :: rest -> Engine.listening engine (fun () -> listening rest f)

let await t ~seconds look =
  let until = Unix.gettimeofday () +. seconds in
  let rec go () =
    let left = until -. Unix.gettimeofday () in
    match listening (all t) (fun () -> Bell.wait bell ~seconds:(Float.min left look_again) look) with
    | None when left > look_again -> List.iter (fun (_, engine) -> Engine.settle engine (Clock.now ())) (all t); go ()
    | found -> found
  in
  match look () with None when seconds > 0. -> go () | found -> found
