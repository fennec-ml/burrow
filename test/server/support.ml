include Hunt_unit

let d = Bson.doc
let i = Bson.int
let s = Bson.str
let l = Bson.array
let yes = Bson.bool true
let no = Bson.bool false
let refused n f = check_raises (Printf.sprintf "refused with %d" n) (function Query.Refused.Refused (m, _) -> m = n | _ -> false) f

(* BSON as no one of us would write it *)
let int32 n = let b = Bytes.create 4 in Bytes.set_int32_le b 0 (Int32.of_int n); Bytes.to_string b
let nested n = String.concat "" (List.init n (fun k -> int32 (5 + (8 * (n - k))) ^ "\003a\000")) ^ int32 5 ^ String.make (n + 1) '\000'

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
  flow : unit -> [ `Generic | `Unix ] Eio.Net.stream_socket_ty Eio.Resource.t;
  events : Event.t list ref;
  env : Eio_unix.Stdenv.base;
  finish : unit -> unit;
}

let start ~env ~sw ?(dir = directory ()) ?users ?read_only ?max_message_bytes ?max_connections ?max_command_memory ?replica_set ?log ?test_commands () =
  let net = Eio.Stdenv.net env in
  let databases = Burrow.Databases.at ~sw ~durability:No_sync (Filename.concat dir "data") in
  let addr = `Unix (Filename.concat dir "s") and events = ref [] in
  let on_event e = events := e :: !events in
  let server =
    Burrow_server.make ~sw ?users ?read_only ?max_message_bytes ?max_connections ?max_command_memory ?replica_set ?log ?test_commands ~slow_ms:10_000 ~on_event
      databases
  in
  ignore (Burrow_server.listen server ~net addr);
  { databases; connect = (fun ?login () -> Client.connect ~sw ~net ?login addr); flow = (fun () -> Eio.Net.connect ~sw net addr); events; env;
    finish = (fun () -> Burrow_server.finish server) }

let with_server ?(seconds = 120.) ?dir ?users ?read_only ?max_message_bytes ?max_connections ?max_command_memory ?replica_set ?log ?test_commands f =
  Eio_main.run @@ fun env ->
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) seconds @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  f (start ~env ~sw ?dir ?users ?read_only ?max_message_bytes ?max_connections ?max_command_memory ?replica_set ?log ?test_commands ())

(* for what a server does by itself *)
let rec wait_until ?(tries = 1000) what is_so = if not (is_so ()) then if tries = 0 then fail what else begin Eio_unix.sleep 0.01; wait_until ~tries:(tries - 1) what is_so end

(* the commands of one client, in the database t *)
let with_client ?log f = with_server ?log (fun server -> let c = server.connect () in f server (fun command -> Client.run c ~db:"t" command))

(* a connection for bytes, and not for commands *)
type socket = { write : string -> unit; from : Eio.Buf_read.t; close : unit -> unit }

let socket server =
  let flow = server.flow () in
  { write = (fun bytes -> Eio.Flow.copy_string bytes flow); from = Eio.Buf_read.of_flow flow ~max_size:100_000_000; close = (fun () -> Eio.Flow.close flow) }

let message socket =
  let head = Eio.Buf_read.take 4 socket.from in
  head ^ Eio.Buf_read.take (Frame.length (Bytes.of_string head) 0 - 4) socket.from

let get path answer =
  let step v name = match (v, int_of_string_opt name) with Bson.Array l, Some n -> List.nth_opt l n | v, _ -> Bson.get v name in
  Option.value ~default:Bson.Null (List.fold_left (fun v name -> Option.bind v (fun v -> step v name)) (Some answer) (String.split_on_char '.' path))

let is what path expected answer = check_eq (what ^ ": " ^ path) ~show:Bson.to_string ~equal:Bson.equal ~expected ~got:(get path answer)
let batch answer = match get "cursor.firstBatch" answer with Array l -> l | _ -> ( match get "cursor.nextBatch" answer with Array l -> l | _ -> [])
let ids answer = l (List.map (get "_id") (batch answer))
let cursor answer = get "cursor.id" answer

(* ---- whole commands, one after the other, that a real mongod was asked: see ../conformance ------------------------------ *)

(* as record.js has it *)
let differs =
  [ "ok"; "id"; "ns"; "nss"; "uuid"; "errmsg"; "$clusterTime"; "operationTime"; "commitQuorum"; "command"; "serverInfo"; "serverParameters"; "explainVersion";
    "isCached"; "memLimit"; "optimizationTimeMillis"; "queryHash"; "queryShapeHash"; "planCacheShapeHash"; "planCacheKey" ]

let rec kept : Bson.t -> Bson.t = function
  | Document fields -> Document (List.filter_map (fun (name, v) -> if List.mem name differs then None else Some (name, kept v)) fields)
  | Array all -> Array (List.map kept all)
  | v -> v

let session () : Bson.t = Document [ ("id", Binary { subtype = 4; data = Mirage_crypto_rng.generate 16 }) ]
let numbered session n more = [ ("lsid", session); ("txnNumber", Bson.Int64 (Int64.of_int n)) ] @ more

(* the statements of a transaction, and its end *)
let next session n = numbered session n [ ("autocommit", no) ]
let first session n = next session n @ [ ("startTransaction", yes) ]
let commit = [ ("commitTransaction", i 1) ]
let abort = [ ("abortTransaction", i 1) ]
let transient = l [ s "TransientTransactionError" ]

(* A command that says {in: "a1"} is a statement in the first transaction of the client a, and begins it if it is the first of that name.
   [alike]: refusals are compared with their words, after this has made of an answer what matters of it. *)
let as_recorded ?replica_set ?alike topic =
  with_server ?replica_set (fun server ->
      let client = server.connect () and sessions = Hashtbl.create 4 in
      let statement ~db it fields =
        let who = it.[0] in
        let session, last, number = Option.value ~default:(session (), "", 0) (Hashtbl.find_opt sessions who) in
        let is_first = last <> it in
        let number = if is_first then number + 1 else number in
        Hashtbl.replace sessions who (session, it, number);
        let more = ("autocommit", no) :: (if is_first then [ ("startTransaction", yes) ] else []) in
        let verb = List.mem_assoc "commitTransaction" fields || List.mem_assoc "abortTransaction" fields in
        let answer = Client.ask client ~db:(if verb then "admin" else db) (fields @ numbered session number more) in
        match (get "ok" answer, get "errorLabels" answer) with
        | (Float 1. | Int 1), _ -> if verb then d [] else kept answer
        (* a driver does not say that there was nothing to give up *)
        | _ when List.mem_assoc "abortTransaction" fields -> d []
        | _, Null -> raise (Query.Refused.Refused (Option.get (Bson.get_int answer "code"), ""))
        | _, labels -> d [ ("error", get "code" answer); ("errorLabels", labels) ]
      in
      let answer cmd =
        let ours, fields = List.partition (fun (name, _) -> name = "$db" || name = "in") (Bson.fields cmd) in
        let db = match List.assoc_opt "$db" ours with Some (String db) -> db | _ -> topic in
        match List.assoc_opt "in" ours with
        | Some (String it) -> statement ~db it fields
        | _ -> (
          match kept (Client.run client ~db fields) with
          | answer -> answer
          | exception Query.Refused.Refused (code, why) when alike <> None -> d [ ("error", i code); ("says", s why) ])
      in
      let alike = Option.value ~default:Fun.id alike in
      let rows = List.map (fun (r : Answers.row) -> { r with mongod = alike r.mongod; burrow = alike r.burrow }) (Answers.ask topic answer) in
      Option.iter fail (Answers.differences rows))
