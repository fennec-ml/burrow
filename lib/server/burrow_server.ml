module Role = Role
module Event = Event
module Failing = Failing
module Program = Program
module Client = Client
module Replication = Replication

let version = Status.version
let error_name = Codes.name
let misfit = Misfit.info

type user = { name : string; password : string; roles : Role.t list }

let user ?(roles = [ Role.root ]) name ~password =
  (try Password.check password with Query.Refused.Refused (_, why) -> invalid_arg why);
  { name; password; roles }

type replica_set = Replica_set.t

let replica_set ?host ?begun name = Replica_set.make ?host ?begun name

type profiling = { sample_rate : float; settings : Profiles.settings }

let profiling ?(sample_rate = 1.) ?filter what =
  if not (sample_rate >= 0. && sample_rate <= 1.) then invalid_arg "the sample rate is from 0 to 1";
  { sample_rate; settings = { level = (match what with `Nothing -> 0 | `Slow -> 1 | `All -> 2); filter = Option.map Profiles.filter filter } }

type t = { server : Server.t; hear : Event.t -> unit; mutable clients : int; mutable closed : unit Eio.Promise.t list  (* one for each address *) }

let seeded = lazy (Mirage_crypto_rng_unix.use_default ())

let account (tuning : Tuning.t) u =
  let account = Account.make u.name ~db:Accounts.home in
  Account.can_log_in account (Account.with_password ~mechanisms:[ Sha256 ] ~rounds:(fun _ -> tuning.sha256_rounds) ~user:u.name u.password);
  (account, u.roles)

(* As many of the files that a process may have open are left for its databases, and for whatever else it does, as MongoDB leaves. *)
let for_connections () = 4 * Machine.open_files () / 5

let make ~sw ?(users = []) ?(login_needed = false) ?(read_only = false) ?replica_set ?log ?(max_message_bytes = 48_000_000) ?(max_connections = 10_000)
    ?max_command_memory ?(test_commands = false) ?(on_event = ignore) ?slow_ms ?(profiling = profiling `Nothing) ?program databases =
  Lazy.force seeded;
  (* the first database does it as well, but there may be none yet *)
  Burrow_system.install ();
  let usual = Tuning.usual ?slow_ms ?command_memory:max_command_memory ~memory:Machine.limit () in
  let tuning = { usual with sample_rate = profiling.sample_rate } in
  let accounts = Accounts.make databases ~given:(List.map (account tuning) users) ~required:login_needed in
  let server =
    Server.make ~sw ~read_only ~max_message_bytes ~most_connections:(min max_connections (for_connections ())) ~accounts ~tuning ~profiling:profiling.settings ?replica_set ?log ?program
      ~test_commands databases
  in
  Member.resume server;
  let hear (e : Event.t) = match e.what with (Came | Went | Says _) when tuning.quiet -> () | _ -> on_event e in
  Server.look_after server ~unusable:(fun ~db ~why ->
      hear { at = Unix.gettimeofday (); connection = 0; peer = ""; user = None; what = Unusable { db; why } });
  { server; hear; clients = 0; closed = [] }

let configuration t = Option.bind t.server.replica_set (fun (s : Replica_set.t) -> Option.map Configuration.document s.configuration)
let set_parameter t name text = Parameters.start t.server name text
let finish t = Server.finish t.server; List.iter Eio.Promise.await t.closed

(* ---- connections ------------------------------------------------------------------------------------- *)

(* [host:port], as an address of MongoDB has it *)
let host_and_port = function
  | Unix.ADDR_INET (ip, port) ->
    let ip = Unix.string_of_inet_addr ip in
    Printf.sprintf "%s:%d" (if String.contains ip ':' then "[" ^ ip ^ "]" else ip) port
  | ADDR_UNIX path -> path

let shown address = host_and_port (Eio_unix.Net.sockaddr_to_unix address)

(* Answers are small, and not to wait for more; and who has vanished without a word is to be noticed. *)
let prepare flow =
  match Eio_unix.Resource.fd_opt flow with
  | None -> "localhost"
  | Some fd ->
    Eio_unix.Fd.use_exn "prepare" fd (fun fd ->
        (try Unix.setsockopt fd TCP_NODELAY true; Unix.setsockopt fd SO_KEEPALIVE true with Unix.Unix_error _ -> ());
        host_and_port (Unix.getsockname fd))

let is_local : Eio.Net.Sockaddr.stream -> bool = function
  | `Unix _ -> true
  | `Tcp (ip, _) ->
    let ip = Unix.string_of_inet_addr (Eio_unix.Net.Ipaddr.to_unix ip) in
    ip = "::1" || List.exists (fun prefix -> String.starts_with ~prefix ip) [ "127."; "::ffff:127." ]

type language = Tls | Plain | Nothing

(* The first bytes of TLS say what it is. As the length of a message they would be far more than a client begins with. *)
let rec language flow ~tries =
  match Eio_unix.Resource.fd_opt flow with
  | None -> Tls
  | Some fd -> (
    let first = Bytes.create 3 in
    match Eio_unix.Fd.use_exn "peek" fd (fun fd -> Eio_unix.await_readable fd; Unix.recv fd first 0 3 [ MSG_PEEK ]) with
    | 0 -> Nothing
    | n when n < 3 && tries > 0 -> Eio_unix.sleep 0.05; language flow ~tries:(tries - 1)
    | n -> if n = 3 && Bytes.get first 0 = '\022' && Bytes.get first 1 = '\003' && Bytes.get first 2 <> '\000' then Tls else Plain)

exception Silent
exception No_tls of string

let () =
  Printexc.register_printer (function
    | Silent -> Some "the client did not begin to speak TLS"
    | No_tls why -> Some why
    | _ -> None)

(* who has not begun to speak TLS by then does not mean to *)
let patience = 30.

let in_time f = Eio.Fiber.first f (fun () -> Eio_unix.sleep patience; raise Silent)

let client t ?tls ~plain_too flow address =
  let peer = host_and_port (Eio_unix.Net.sockaddr_to_unix address) and reached = prepare flow and local = is_local address in
  let tell what = t.hear { at = Unix.gettimeofday (); connection = 0; peer; user = None; what } in
  let serve flow = Connection.serve t.server flow ~local ~reached ~hear:t.hear peer in
  let encrypted config () =
    match language flow ~tries:100 with
    | Tls -> (
      try Some (Tls_eio.server_of_flow config (Wire.beneath_tls t.server.arrivals flow))
      with End_of_file -> raise (No_tls "the client ended the connection while TLS was being agreed on, as one does that does not trust the certificate"))
    | Plain when not plain_too -> raise (No_tls "the client does not speak TLS, without which nobody is let in here")
    | Plain | Nothing (* it has gone already, as who only looks whether the port is open *) -> None
  in
  if t.clients >= t.server.most_connections then begin Counts.turn_away t.server.counts; tell Turned_away end
  else begin
    t.clients <- t.clients + 1;
    Fun.protect ~finally:(fun () -> t.clients <- t.clients - 1) @@ fun () ->
    match Option.bind tls (fun config -> in_time (encrypted config)) with
    | Some flow -> serve flow
    | None -> serve flow
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception e -> tell (Broken e)
  end

(* A process that has as many files open as it may is no reason to end: some of them will be closed. *)
let moment = 0.1

(* Some versions of Eio pass on what the system says about a port as it is, and others wrap it. *)
let with_address addr e =
  let named e what = Unix.Unix_error (e, what, shown addr) in
  match e with
  | Unix.Unix_error (e, what, _) -> named e what
  | Eio.Io ((Eio.Exn.X from | Eio.Fs.E (Already_exists from | Not_found from | Permission_denied from)), _) -> (
    match from with Eio_unix.Unix_error (e, what, _) -> named e what | _ -> e)
  | e -> e

let listen t ~net ?tls ?(plain_too = false) addr =
  let broken e = t.hear { at = Unix.gettimeofday (); connection = 0; peer = ""; user = None; what = Broken e } in
  let reached, reach = Eio.Promise.create () and closed, close = Eio.Promise.create () in
  let rec accept clients socket =
    (match Eio.Net.accept_fork ~sw:clients socket ~on_error:broken (client t ?tls ~plain_too) with
     | () -> ()
     | exception (Eio.Cancel.Cancelled _ as e) -> raise e
     | exception e -> broken e; Eio_unix.sleep moment);
    accept clients socket
  in
  (* the socket goes before the clients do, and its file with it *)
  let listening clients =
    Eio.Switch.run ~name:"listening" @@ fun sw ->
    match Eio.Net.listen ~sw ~backlog:1024 ~reuse_addr:true net addr with
    | exception e -> Eio.Promise.resolve_error reach (with_address addr e)
    | socket ->
      Eio.Promise.resolve_ok reach (Eio.Net.listening_addr socket);
      Eio.Fiber.first (fun () -> accept clients socket) (fun () -> Eio.Promise.await t.server.ending)
  in
  Eio.Fiber.fork_daemon ~sw:t.server.sw (fun () ->
      Eio.Switch.run ~name:"clients" (fun clients -> Fun.protect (fun () -> listening clients) ~finally:(Eio.Promise.resolve close));
      `Stop_daemon);
  t.closed <- closed :: t.closed;
  Eio.Promise.await_exn reached

let serve ~sw ~net ?(addr = `Tcp (Eio.Net.Ipaddr.V4.loopback, Url.default_port)) ?users ?read_only ?replica_set ?log ?tls ?max_message_bytes ?max_connections
    ?max_command_memory ?test_commands ?on_event ?slow_ms databases =
  let t = make ~sw ?users ?read_only ?replica_set ?log ?max_message_bytes ?max_connections ?max_command_memory ?test_commands ?on_event ?slow_ms databases in
  ignore (listen t ~net ?tls addr : Eio.Net.Sockaddr.stream)

(* ---- by an address -------------------------------------------------------------------------------------- *)

(* This machine by its own name needs no one to look it up, and there can be no one. *)
let addresses net host ~port : Eio.Net.Sockaddr.stream list =
  match Unix.inet_addr_of_string (if host = "localhost" then "127.0.0.1" else host) with
  | ip -> [ `Tcp (Eio_unix.Net.Ipaddr.of_unix ip, port) ]
  | exception Failure _ -> Eio.Net.getaddrinfo_stream net host ~service:(string_of_int port)

let address_of net (e : Url.endpoint) =
  match addresses net e.host ~port:e.port with
  | address :: _ -> address
  | [] -> failwith (Printf.sprintf "%S is not the name or address of this machine" e.host)

let tls ~cert ~key =
  let wrong fmt = Printf.ksprintf failwith fmt in
  let read what decode file =
    match decode (In_channel.with_open_bin file In_channel.input_all) with Ok v -> v | Error (`Msg why) -> wrong "%s is not a %s in PEM: %s" file what why
  in
  let chain = match read "certificate" X509.Certificate.decode_pem_multiple cert with [] -> wrong "%s has no certificate in PEM" cert | chain -> chain in
  let its_key = read "private key" X509.Private_key.decode_pem key in
  match Tls.Config.server ~certificates:(`Single (chain, its_key)) () with
  | Ok config -> config
  | Error (`Msg why) -> wrong "the key in %s and the certificate in %s do not go together: %s" key cert why

let serve_endpoint ~sw ~net ?on_event ?slow_ms (e : Url.endpoint) databases =
  let users = match e.login with Some (name, password) -> [ user name ~password ] | None -> [] in
  serve ~sw ~net ~addr:(address_of net e) ~users ~read_only:e.read_only ?replica_set:(Option.map replica_set e.replica_set) ?tls:(Option.map (fun (cert, key) -> tls ~cert ~key) e.tls)
    ?on_event ?slow_ms databases
