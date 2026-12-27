type t = { pid : int; port : int; alive : Unix.file_descr; stopped : bool Atomic.t }

let executable p = match (Unix.access p [ X_OK ], (Unix.stat p).st_kind) with (), S_REG -> true | _ -> false | exception Unix.Unix_error _ -> false

let find () =
  let path = String.split_on_char ':' (Option.value ~default:"" (Sys.getenv_opt "PATH")) in
  List.find_opt executable (List.map (fun d -> Filename.concat d "mongod") (path @ [ "/opt/homebrew/bin"; "/usr/local/bin"; "/usr/bin"; "/snap/bin" ]))

(* Below the ports that systems give to connections, from 32768 on: one of those could be gone again before the server has it. *)
let ports = lazy (Random.State.make_self_init ()) (* each fork of a program has its own *)

let rec free_port () =
  let port = 20_000 + Random.State.int (Lazy.force ports) 12_000 and s = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  let free = Fun.protect ~finally:(fun () -> Unix.close s) (fun () ->
      match Unix.bind s (ADDR_INET (Unix.inet_addr_loopback, port)) with () -> true | exception Unix.Unix_error ((EADDRINUSE | EACCES), _, _) -> false)
  in
  if free then port else free_port ()

(* The shell waits for the server, and for the end of its input. That comes when this program closes it, or dies: the kernel sees
   to that even for a kill -9. Data that is kept gets a proper shutdown. *)
let keeper ~temporary =
  Printf.sprintf
    {|dir=$1; shift; trap '' INT HUP; exec 3<&0; "$@" 3<&- & server=$!; (while read -r _; do :; done; kill -%s $server) <&3 >/dev/null 2>&1 & wait $server; code=$?; %s; exit $code|}
    (if temporary then "KILL" else "TERM")
    (if temporary then {|rm -rf "$dir"|} else ":")

(* through the open file, for the file itself may be gone *)
let lines log =
  ignore (Unix.lseek log 0 SEEK_SET);
  String.split_on_char '\n' (In_channel.input_all (Unix.in_channel_of_descr log))

let contains line what =
  let n = String.length what in
  let rec at i = i + n <= String.length line && (String.sub line i n = what || at (i + 1)) in
  at 0

(* its errors, or if there are none, as for an unknown option, the end *)
let last_words log =
  let lines = List.filter (( <> ) "") (lines log) in
  match List.filter (fun l -> contains l {|"s":"E"|} || contains l {|"s":"F"|}) lines with
  | [] -> String.concat "\n" (List.filteri (fun i _ -> i >= List.length lines - 5) lines)
  | errors -> String.concat "\n" errors

(* In memory, where there is a place for that with room enough. Containers have one of 64 MB, which would soon be full. *)
let temp_dir () =
  let shm = "/dev/shm" and room = {|[ -w /dev/shm ] && [ "$(df -Pk /dev/shm | awk 'NR == 2 { print $4 }')" -gt 1000000 ]|} in
  Filename.temp_dir "mongod-" "" ~temp_dir:(if Sys.file_exists shm && Sys.command room = 0 then shm else Filename.get_temp_dir_name ())

let command pool fields = Inbox.block (Raw.command pool Anywhere Plain "admin" (Codec.encode (Bson.Document fields)))

(* Its own connection, for this is before there is a scheduler. *)
let make_primary ~temporary ~port ~running ~listening =
  Raw.init ();
  let pool = Raw.open_ (Printf.sprintf "mongodb://127.0.0.1:%d/?directConnection=true&serverSelectionTimeoutMS=1000&socketTimeoutMS=5000" port) in
  let deadline = Unix.gettimeofday () +. 60. in
  let rec until what =
    if not (what ()) then begin
      running ();
      if Unix.gettimeofday () > deadline then failwith "mongod: it did not become ready within a minute";
      Unix.sleepf 0.01;
      until what
    end
  in
  let host = Bson.String (Printf.sprintf "127.0.0.1:%d" port) in
  (* what a temporary one says it has written need not be on the disk *)
  let set =
    Bson.Document
      [ ("_id", String "burrow"); ("members", Array [ Document [ ("_id", Int 0); ("host", host) ] ]);
        ("writeConcernMajorityJournalDefault", Bool (not temporary)) ]
  in
  let answer fields = let o = command pool fields in if o.whose = 0 then Some o.answer else None in
  (* data from before, when it perhaps had another port *)
  let move () =
    match Option.bind (answer [ ("replSetGetConfig", Int 1) ]) (fun a -> Bson.get a "config") with
    | None -> false
    | Some config ->
      let version = Option.value ~default:1 (Bson.get_int config "version") in
      let had = match Bson.get_list config "members" with Some (m :: _) -> Bson.get m "host" | _ -> None in
      had = Some host
      || Option.is_some
           (answer [ ("replSetReconfig", Bson.Document (Bson.fields set @ [ ("version", Bson.Int (version + 1)) ])); ("force", Bool true) ])
  in
  Fun.protect
    ~finally:(fun () -> ignore (Inbox.block (Raw.close pool)))
    (fun () ->
      (* not by asking the port, which may be that of another server *)
      until listening;
      until (fun () -> let o = command pool [ ("replSetInitiate", set) ] in o.whose = 0 || (o.code = 23 && move ()));
      until (fun () -> Option.bind (answer [ ("hello", Int 1) ]) (fun a -> Bson.get a "isWritablePrimary") = Some (Bool true)))

let rec wait pid = match Unix.waitpid [] pid with _ -> () | exception Unix.Unix_error (EINTR, _, _) -> wait pid | exception Unix.Unix_error _ -> ()

let stop t =
  if not (Atomic.exchange t.stopped true) then begin
    Unix.close t.alive;
    wait t.pid
  end

let rec start ?dir ?port ?(arguments = []) () =
  let mongod =
    match find () with
    | Some path -> path
    | None -> failwith "mongod is not installed: see https://www.mongodb.com/docs/manual/installation, or brew install mongodb-community"
  in
  let temporary = dir = None in
  let place =
    match dir with
    | Some dir -> if not (Sys.file_exists dir) then Unix.mkdir dir 0o700; dir
    | None -> temp_dir ()
  in
  let chosen = match port with Some p -> p | None -> free_port () in
  let log = Unix.openfile (Filename.concat place "mongod.log") [ O_RDWR; O_APPEND; O_CREAT; O_TRUNC; O_CLOEXEC ] 0o600 in
  let ours, alive = Unix.pipe ~cloexec:true () in
  let args =
    [ "/bin/sh"; "-c"; keeper ~temporary; "mongod"; place; mongod; "--dbpath"; place; "--port"; string_of_int chosen; "--bind_ip"; "127.0.0.1";
      "--nounixsocket"; "--replSet"; "burrow"; "--setParameter"; "diagnosticDataCollectionEnabled=false" ]
    @ (if temporary then [ "--wiredTigerCacheSizeGB"; "0.25" ] else [])
    @ arguments
  in
  Fun.protect ~finally:(fun () -> Unix.close log) @@ fun () ->
  let pid = Fun.protect ~finally:(fun () -> Unix.close ours) (fun () -> Unix.create_process "/bin/sh" (Array.of_list args) ours log log) in
  let t = { pid; port = chosen; alive; stopped = Atomic.make false } in
  let running () =
    match Unix.waitpid [ WNOHANG ] pid with
    | 0, _ -> ()
    | _ -> Atomic.set t.stopped true; Unix.close alive; failwith ("mongod did not start:\n" ^ last_words log)
  in
  let listening () = List.exists (fun l -> contains l "Waiting for connections") (lines log) in
  match make_primary ~temporary ~port:chosen ~running ~listening with
  | () -> t
  | exception Failure why when port = None && contains why "in use" -> start ?dir ~arguments ()
  | exception e -> stop t; raise e

let uri ?(db = "") t = Printf.sprintf "mongodb://127.0.0.1:%d/%s?directConnection=true" t.port db
let with_ f = let t = start () in Fun.protect ~finally:(fun () -> stop t) (fun () -> f t)
