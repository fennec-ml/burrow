(* Three mongods of our own in one replica set, to see what a program goes through when they fail. *)

module Client = Burrow_mongoc.Client
module Mongod = Burrow_mongoc.Mongod

type member = { port : int; data : string; mutable pid : int; mutable keeper : int; mutable life : Unix.file_descr option (* while it runs *) }
type t = { dir : string; members : member list }

let d = Bson.doc
let i = Bson.int
let s = Bson.str
let host m = Printf.sprintf "127.0.0.1:%d" m.port

(* It ends when its input does, that is with this program. The first line that comes back is its number. *)
let keeper =
  {|exec 3<&0 2>/dev/null; "$@" >"$0" 2>&1 3<&- & server=$!; echo $server; (while read -r _; do :; done; kill -KILL $server) <&3 >/dev/null & wait $server|}

let run m =
  let ours, life = Unix.pipe ~cloexec:true () and answer, said = Unix.pipe ~cloexec:true () in
  let args =
    [ "/bin/sh"; "-c"; keeper; m.data ^ "/log"; Option.get (Mongod.find ()); "--dbpath"; m.data; "--port"; string_of_int m.port; "--bind_ip";
      "127.0.0.1"; "--nounixsocket"; "--replSet"; "three"; "--wiredTigerCacheSizeGB"; "0.25"; "--setParameter"; "diagnosticDataCollectionEnabled=false";
      "--setParameter"; "enableTestCommands=1" ]
  in
  m.keeper <- Unix.create_process "/bin/sh" (Array.of_list args) ours said Unix.stderr;
  List.iter Unix.close [ ours; said ];
  let from = Unix.in_channel_of_descr answer in
  m.pid <- int_of_string (input_line from);
  close_in from;
  m.life <- Some life

let signal m signal = try Unix.kill m.pid signal with Unix.Unix_error (ESRCH, _, _) -> ()
let freeze m = signal m Sys.sigstop
let thaw m = signal m Sys.sigcont

(* it writes nothing any more when this returns *)
let kill m =
  let over life = signal m Sys.sigkill; Unix.close life; Support.wait m.keeper in
  Option.iter over m.life;
  m.life <- None

let uri ?(options = "") t db =
  Printf.sprintf "mongodb://%s/%s?replicaSet=three&w=majority&heartbeatFrequencyMS=500&connectTimeoutMS=1000%s"
    (String.concat "," (List.map host t.members)) db options

let alone m = Printf.sprintf "mongodb://%s/?directConnection=true&connectTimeoutMS=500&serverSelectionTimeoutMS=500&socketTimeoutMS=2000" (host m)
let ask m command = Eio.Switch.run (fun sw -> Client.run (Client.connect ~sw (alone m)) ~db:"admin" command)

let rec await f =
  match try f () with Client.Unreachable _ | Query.Refused.Refused _ -> None with
  | Some x -> x
  | None -> Eio_unix.sleep 0.05; await f

let is_primary m = try Bson.get_bool (ask m [ ("hello", i 1) ]) "isWritablePrimary" = Some true with Client.Unreachable _ -> false

let primary ?(other_than = []) t =
  await (fun () -> List.find_opt is_primary (List.filter (fun m -> not (List.memq m other_than)) t.members))

let step_down m = try ignore (ask m [ ("replSetStepDown", i 5); ("force", Bson.bool true) ]) with Client.Unreachable _ -> ()

let rec free_ports n =
  let sockets = List.init n (fun _ -> Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0) in
  let bound s =
    Unix.bind s (ADDR_INET (Unix.inet_addr_loopback, 20_000 + Random.int 12_000));
    match Unix.getsockname s with ADDR_INET (_, port) -> port | ADDR_UNIX _ -> 0
  in
  match Fun.protect ~finally:(fun () -> List.iter Unix.close sockets) (fun () -> List.map bound sockets) with
  | ports -> ports
  | exception Unix.Unix_error ((EADDRINUSE | EACCES), _, _) -> free_ports n

(* in memory if it can be, as for Mongod: three servers wait for the disk a lot when they start *)
let temp_dir () =
  let room = {|[ -w /dev/shm ] && [ "$(df -Pk /dev/shm | awk 'NR == 2 { print $4 }')" -gt 1000000 ]|} in
  Filename.temp_dir "three-" "" ~temp_dir:(if Sys.command room = 0 then "/dev/shm" else Filename.get_temp_dir_name ())

(* One that fails is noticed after a second, and not after ten as usual. A write is safe when two have it in memory, for never more
   than one is killed: so it does not wait for three disks. *)
let start () =
  Random.self_init ();
  let dir = temp_dir () in
  let member port =
    let m = { port; data = Filename.concat dir (string_of_int port); pid = 0; keeper = 0; life = None } in
    Unix.mkdir m.data 0o700;
    run m;
    m
  in
  let t = { dir; members = List.map member (free_ports 3) } in
  let configuration =
    d
      [ ("_id", s "three"); ("members", Bson.array (List.mapi (fun n m -> d [ ("_id", i n); ("host", s (host m)) ]) t.members));
        ("writeConcernMajorityJournalDefault", Bson.bool false);
        ("settings", d [ ("electionTimeoutMillis", i 1000); ("heartbeatIntervalMillis", i 200); ("heartbeatTimeoutSecs", i 1) ]) ]
  in
  List.iter (fun m -> await (fun () -> ignore (ask m [ ("ping", i 1) ]); Some ())) t.members;
  (* on a busy machine the answer can come too late, and then it is done already *)
  await (fun () -> match ask (List.hd t.members) [ ("replSetInitiate", configuration) ] with _ -> Some () | exception Query.Refused.Refused (23, _) -> Some ());
  ignore (primary t);
  t

let stop t =
  List.iter kill t.members;
  ignore (Sys.command ("rm -rf " ^ Filename.quote t.dir))
