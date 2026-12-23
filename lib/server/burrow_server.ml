module Role = Role
module Event = Event
module Failing = Failing
module Client = Client
module Replication = Replication

type user = { name : string; password : string; roles : Role.t list }

let user ?(roles = [ Role.Root ]) name ~password = { name; password; roles }

type replica_set = Replica_set.t

let replica_set ?host name = Replica_set.make ?host name
let seeded = lazy (Mirage_crypto_rng_unix.use_default ())
let login u : Server.login = { user = u.name; credential = Scram.credential ~salt:(Mirage_crypto_rng.generate Scram.salt_length) u.password; roles = u.roles }
let shown address = Format.asprintf "%a" Eio.Net.Sockaddr.pp address

(* [host:port], as an address of MongoDB has it *)
let host_and_port = function
  | Unix.ADDR_INET (ip, port) ->
    let ip = Unix.string_of_inet_addr ip in
    Printf.sprintf "%s:%d" (if String.contains ip ':' then "[" ^ ip ^ "]" else ip) port
  | ADDR_UNIX path -> path

(* Answers are small, and not to wait for more; and who has vanished without a word is to be noticed. *)
let prepare flow =
  match Eio_unix.Resource.fd_opt flow with
  | None -> lazy "localhost"
  | Some fd ->
    Eio_unix.Fd.use_exn "prepare" fd (fun fd ->
        (try Unix.setsockopt fd TCP_NODELAY true; Unix.setsockopt fd SO_KEEPALIVE true with Unix.Unix_error _ -> ());
        let here = Unix.getsockname fd in
        lazy (host_and_port here))

let serve ~sw ~net ?(addr = `Tcp (Eio.Net.Ipaddr.V4.loopback, Url.default_port)) ?(users = []) ?(read_only = false) ?replica_set ?tls
    ?(max_message_bytes = 48_000_000) ?(max_connections = 10_000) ?(test_commands = false) ?(on_event = ignore) ?slow_ms databases =
  Lazy.force seeded;
  let server = Server.make ~sw ~read_only ~max_message_bytes ~most_connections:max_connections ~logins:(List.map login users) ?replica_set ~test_commands databases in
  Server.look_after server;
  let endpoint = Connection.endpoint ?slow_ms server in
  let broken peer e = on_event { Event.at = Unix.gettimeofday (); peer; user = None; what = Broken e } in
  let client flow address =
    let peer = shown address and reached = prepare flow in
    match tls with
    | None -> Connection.serve endpoint flow ~reached ~hear:on_event peer
    | Some config -> (
      match Tls_eio.server_of_flow config flow with
      | flow -> Connection.serve endpoint flow ~reached ~hear:on_event peer
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception e -> broken peer e)
  in
  let socket = Eio.Net.listen ~sw ~backlog:1024 ~reuse_addr:true net addr in
  Eio.Fiber.fork_daemon ~sw (fun () -> Eio.Net.run_server ~max_connections ~on_error:(broken "") socket client)

let address_of net (e : Url.endpoint) =
  match Eio.Net.getaddrinfo_stream net e.host ~service:(string_of_int e.port) with
  | address :: _ -> address
  | [] -> failwith (Printf.sprintf "%S is not the name or address of this machine" e.host)

let tls_of_files (cert, key) =
  let read what decode file =
    match decode (In_channel.with_open_bin file In_channel.input_all) with
    | Ok v -> v
    | Error (`Msg why) -> failwith (Printf.sprintf "%s is not a %s in PEM: %s" file what why)
  in
  let chain = read "certificate" X509.Certificate.decode_pem_multiple cert in
  let key = read "private key" X509.Private_key.decode_pem key in
  match Tls.Config.server ~certificates:(`Single (chain, key)) () with Ok config -> config | Error (`Msg why) -> failwith why

let serve_endpoint ~sw ~net ?on_event ?slow_ms (e : Url.endpoint) databases =
  let users = match e.login with Some (name, password) -> [ user name ~password ] | None -> [] in
  serve ~sw ~net ~addr:(address_of net e) ~users ~read_only:e.read_only ?tls:(Option.map tls_of_files e.tls) ?on_event ?slow_ms databases
