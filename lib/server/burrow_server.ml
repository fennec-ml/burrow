module Role = Role
module Event = Event
module Client = Client
module Replication = Replication

type user = { name : string; password : string; roles : Role.t list }

let user ?(roles = [ Role.Root ]) name ~password = { name; password; roles }
let seeded = lazy (Mirage_crypto_rng_unix.use_default ())
let peer address = Format.asprintf "%a" Eio.Net.Sockaddr.pp address

let serve ~sw ~net ?(addr = `Tcp (Eio.Net.Ipaddr.V4.loopback, Url.default_port)) ?(users = []) ?(read_only = false) ?tls
    ?(max_message_bytes = 48_000_000) ?(max_connections = 1000) ?(on_event = ignore) ?slow_ms databases =
  Lazy.force seeded;
  let logins = Hashtbl.create 8 in
  List.iter
    (fun u -> Hashtbl.replace logins u.name (Scram.credential ~salt:(Mirage_crypto_rng.generate Scram.salt_length) u.password, u.roles))
    users;
  let endpoint =
    { Connection.server = { databases; cursors = Cursors.create (); read_only; max_message_bytes };
      logins; secret = Mirage_crypto_rng.generate 32; slow_ms; heard = on_event; open_ = Atomic.make 0 }
  in
  let broken peer e = on_event { Event.at = Unix.gettimeofday (); peer; user = None; what = Broken e } in
  let client flow address =
    let peer = peer address in
    match tls with
    | None -> Connection.serve endpoint flow ~peer
    | Some config -> (
      match Tls_eio.server_of_flow config flow with
      | flow -> Connection.serve endpoint flow ~peer
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception e -> broken peer e)
  in
  let socket = Eio.Net.listen ~sw ~backlog:128 ~reuse_addr:true net addr in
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
