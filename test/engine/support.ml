include Hunt_unit

let d = Bson.doc
let i = Bson.int
let s = Bson.str
let l = Bson.array
let all = d []
let up = i 1
let down = i (-1)
let show_docs docs = String.concat "\n" (List.map Bson.to_string docs)
let dirs = ref 0

let rec remove path =
  if Sys.is_directory path then begin
    Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
    Unix.rmdir path
  end
  else Sys.remove path

(* a new directory, gone at the end *)
let directory () =
  incr dirs;
  let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "burrow-test-%d-%d" (Unix.getpid ()) !dirs) in
  if Sys.file_exists dir then remove dir;
  let me = Unix.getpid () in
  at_exit (fun () -> if Unix.getpid () = me && Sys.file_exists dir then remove dir);
  dir

let eio f = Eio_main.run (fun _ -> Eio.Switch.run f)

let using ?query_limit ?oplog_keep ?(dir = directory ()) ~sw f =
  let db = Engine.open_ ~sw ~durability:No_sync ?query_limit ?oplog_keep dir in
  Fun.protect ~finally:(fun () -> Engine.close db) (fun () -> f db)

let with_db ?query_limit ?oplog_keep ?dir f = eio (fun sw -> using ?query_limit ?oplog_keep ?dir ~sw f)
let with_docs docs f = with_db (fun db -> let c = Engine.collection db "t" in List.iter (fun x -> ignore (Engine.insert db c x)) docs; f db c)

let index ?(unique = false) ?(sparse = false) ?partial ?expire_after db c keys =
  let keys = d keys in
  let name = String.concat "_" (List.map (fun (n, v) -> n ^ "_" ^ Bson.to_string v) (Bson.fields keys)) in
  let name = if partial = None then name else name ^ "_partial" in
  Engine.ensure_index db c ~name ~keys ~unique ~sparse ?partial ?expire_after

let refused n f = check_raises (Printf.sprintf "refused with %d" n) (function Refused.Refused (m, _) -> m = n | _ -> false) f
let ids docs = List.map (fun x -> Bson.to_string (Option.get (Bson.get x "_id"))) docs
let check_docs what expected got = check_eq what ~show:show_docs ~equal:(List.equal Bson.same) ~expected ~got
let check_ids what expected got = check_eq what ~show:(String.concat ",") ~expected ~got:(ids got)
let set fields = d [ ("$set", d fields) ]
