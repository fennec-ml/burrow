module Names = Map.Make (String)

type t = { sw : Eio.Switch.t; dir : string; durability : Store.durability; asked : Engine.t Names.t Atomic.t (* those that were asked for here *) }

let at ~sw ?(durability = Store.Full) dir = { sw; dir; durability; asked = Atomic.make Names.empty }

let valid_name name =
  name <> "" && String.length name <= 63 && not (String.exists (fun c -> String.contains "/\\. \"$*<>:|?\000" c) name)

exception Invalid_name of string

let path t name = if valid_name name then Filename.concat t.dir name else raise (Invalid_name name)

(* An endpoint asks with every command, which is not to cost it a look at the disk. *)
let open_already t name =
  match Names.find_opt name (Atomic.get t.asked) with Some engine when not (Engine.is_closed engine) -> Some engine | _ -> None

let exists t name = Option.is_some (open_already t name) || (valid_name name && Sys.file_exists (Filename.concat (path t name) "data.mdb"))

(* What this process has open, by the directory. Opening one takes a while in which other fibers run, so no lock can be held
   meanwhile. Who comes then waits for a promise. *)
type state = Open of Engine.t | Changing of unit Eio.Promise.t

let lock = Mutex.create ()
let states : (string, state) Hashtbl.t = Hashtbl.create 8

let settle dir state over =
  Mutex.protect lock (fun () -> match state with Some state -> Hashtbl.replace states dir state | None -> Hashtbl.remove states dir);
  Eio.Promise.resolve over ()

let rec open_in t dir =
  let changing, over = Eio.Promise.create () in
  let before =
    Mutex.protect lock (fun () ->
        match Hashtbl.find_opt states dir with
        | Some (Open engine) when Engine.is_closed engine -> Hashtbl.replace states dir (Changing changing); None
        | None -> Hashtbl.replace states dir (Changing changing); None
        | there -> there)
  in
  match before with
  | Some (Open engine) -> engine
  | Some (Changing other) -> Waiting.await other; open_in t dir
  | None -> (
    match Engine.open_ ~sw:t.sw ~durability:t.durability dir with
    | engine -> settle dir (Some (Open engine)) over; engine
    | exception e -> settle dir None over; raise e)

let rec remember t name engine =
  let asked = Atomic.get t.asked in
  if not (Atomic.compare_and_set t.asked asked (Names.add name engine asked)) then remember t name engine

let open_ t name =
  let engine = open_in t (Store.directory (path t name)) in
  remember t name engine;
  engine

let opened t = List.filter (fun (_, engine) -> not (Engine.is_closed engine)) (Names.bindings (Atomic.get t.asked))

let get t name = match open_already t name with Some engine -> engine | None -> open_ t name
let find t name = match open_already t name with None when exists t name -> Some (open_ t name) | found -> found

let names t =
  match Sys.readdir t.dir with
  | entries -> List.sort String.compare (List.filter (exists t) (Array.to_list entries))
  | exception Sys_error _ -> []
