(* LMDB must not open one file twice in a process, so every way to a database goes through this table. *)
type t = { sw : Eio.Switch.t; dir : string; durability : Store.durability }

let lock = Mutex.create ()
let opened : (string, Engine.t) Hashtbl.t = Hashtbl.create 8

let rec mkdir_p dir =
  if not (Sys.file_exists dir) then begin
    mkdir_p (Filename.dirname dir);
    try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  end

let at ~sw ?(durability = Store.Full) dir = { sw; dir; durability }

let valid_name name =
  name <> "" && String.length name <= 63 && not (String.exists (fun c -> String.contains "/\\. \"$*<>:|?\000" c) name)

exception Invalid_name of string

let path t name = if valid_name name then Filename.concat t.dir name else raise (Invalid_name name)
let exists t name = valid_name name && Sys.file_exists (Filename.concat (path t name) "data.mdb")

let get t name =
  let dir = path t name in
  mkdir_p dir;
  let key = Unix.realpath dir in
  Mutex.protect lock (fun () ->
      match Hashtbl.find_opt opened key with
      | Some engine -> engine
      | None ->
        let engine = Engine.open_ ~sw:t.sw ~durability:t.durability key in
        Hashtbl.replace opened key engine;
        engine)

let find t name = if exists t name then Some (get t name) else None

let names t =
  match Sys.readdir t.dir with
  | entries -> List.sort String.compare (List.filter (exists t) (Array.to_list entries))
  | exception Sys_error _ -> []
