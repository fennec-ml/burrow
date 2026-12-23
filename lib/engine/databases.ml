module Names = Map.Make (String)

type t = { sw : Eio.Switch.t; dir : string; durability : Store.durability; asked : Engine.t Names.t Atomic.t (* those that were asked for here *) }

let lock = Mutex.create ()
let opened : (string, Engine.t) Hashtbl.t = Hashtbl.create 8
let at ~sw ?(durability = Store.Full) dir = { sw; dir; durability; asked = Atomic.make Names.empty }

let valid_name name =
  name <> "" && String.length name <= 63 && not (String.exists (fun c -> String.contains "/\\. \"$*<>:|?\000" c) name)

exception Invalid_name of string

let path t name = if valid_name name then Filename.concat t.dir name else raise (Invalid_name name)

(* An endpoint asks with every command, which is not to cost it a look at the disk. *)
let open_already t name =
  match Names.find_opt name (Atomic.get t.asked) with Some engine when not (Engine.is_closed engine) -> Some engine | _ -> None

let exists t name = Option.is_some (open_already t name) || (valid_name name && Sys.file_exists (Filename.concat (path t name) "data.mdb"))

let open_ t name =
  let dir = Store.directory (path t name) in
  Mutex.protect lock (fun () ->
      let engine =
        match Hashtbl.find_opt opened dir with
        | Some engine when not (Engine.is_closed engine) -> engine
        | _ -> Engine.open_ ~sw:t.sw ~durability:t.durability dir
      in
      Hashtbl.replace opened dir engine;
      Atomic.set t.asked (Names.add name engine (Atomic.get t.asked));
      engine)

let get t name = match open_already t name with Some engine -> engine | None -> open_ t name
let find t name = match open_already t name with None when exists t name -> Some (open_ t name) | found -> found

let names t =
  match Sys.readdir t.dir with
  | entries -> List.sort String.compare (List.filter (exists t) (Array.to_list entries))
  | exception Sys_error _ -> []
