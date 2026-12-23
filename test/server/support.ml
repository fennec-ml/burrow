include Hunt_unit

let d = Bson.doc
let i = Bson.int
let s = Bson.str
let l = Bson.array
let yes = Bson.bool true
let no = Bson.bool false
let refused n f = check_raises (Printf.sprintf "refused with %d" n) (function Query.Refused.Refused (m, _) -> m = n | _ -> false) f

let rec remove path =
  if Sys.is_directory path then begin
    Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
    Unix.rmdir path
  end
  else Sys.remove path

let directory () =
  let dir = Filename.temp_dir "burrow" "" in
  at_exit (fun () -> if Sys.file_exists dir then remove dir);
  dir

type server = {
  databases : Burrow.Databases.t;
  connect : ?login:string * string -> unit -> Client.t;
  socket : unit -> [ `Generic | `Unix ] Eio.Net.stream_socket_ty Eio.Resource.t;
  events : Event.t list ref;
  env : Eio_unix.Stdenv.base;
}

let start ~env ~sw ?(dir = directory ()) ?users ?read_only ?max_message_bytes ?max_connections ?replica_set ?test_commands () =
  let net = Eio.Stdenv.net env in
  let databases = Burrow.Databases.at ~sw ~durability:No_sync (Filename.concat dir "data") in
  let addr = `Unix (Filename.concat dir "s") and events = ref [] in
  Burrow_server.serve ~sw ~net ~addr ?users ?read_only ?max_message_bytes ?max_connections ?replica_set ?test_commands ~slow_ms:10_000 ~on_event:(fun e -> events := e :: !events) databases;
  { databases; connect = (fun ?login () -> Client.connect ~sw ~net ?login addr); socket = (fun () -> Eio.Net.connect ~sw net addr); events; env }

let with_server ?(seconds = 20.) ?dir ?users ?read_only ?max_message_bytes ?max_connections ?replica_set ?test_commands f =
  Eio_main.run @@ fun env ->
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) seconds @@ fun () ->
  Eio.Switch.run @@ fun sw -> f (start ~env ~sw ?dir ?users ?read_only ?max_message_bytes ?max_connections ?replica_set ?test_commands ())

(* the commands of one client, in the database t *)
let with_client f = with_server (fun server -> let c = server.connect () in f server (fun command -> Client.run c ~db:"t" command))

let get path answer =
  let step v name = match (v, int_of_string_opt name) with Bson.Array l, Some n -> List.nth_opt l n | v, _ -> Bson.get v name in
  Option.value ~default:Bson.Null (List.fold_left (fun v name -> Option.bind v (fun v -> step v name)) (Some answer) (String.split_on_char '.' path))

let is what path expected answer = check_eq (what ^ ": " ^ path) ~show:Bson.to_string ~equal:Bson.equal ~expected ~got:(get path answer)
let batch answer = match get "cursor.firstBatch" answer with Array l -> l | _ -> ( match get "cursor.nextBatch" answer with Array l -> l | _ -> [])
let ids answer = l (List.map (get "_id") (batch answer))
let cursor answer = get "cursor.id" answer
