open Bson

exception Impossible of { said : string; plain : string }

let system_error = function
  | Unix.Unix_error (e, _, _) -> Some e
  | Eio.Io ((Eio.Exn.X from | Eio.Net.E (Connection_failure (Refused from)) | Eio.Fs.E (Not_found from | Permission_denied from)), _) -> (
    match from with Eio_unix.Unix_error (e, _, _) -> Some e | _ -> None)
  | _ -> None

(* Not every C library has these words, by which programs know that they have to try another port. *)
let why e = match system_error e with Some EADDRINUSE -> "Address already in use" | Some e -> Unix.error_message e | None -> Printexc.to_string e

let in_plain_words address e =
  match system_error e with
  | Some EADDRINUSE -> Printf.sprintf "%s is taken by another program, which may be a mongod: end that one, or take another port with --port" address
  | Some EACCES -> Printf.sprintf "%s is not for everybody, as no port below 1024 is: take another one with --port" address
  | Some EADDRNOTAVAIL -> Printf.sprintf "%s is no address of this machine: --bind_ip says where to listen" address
  | _ -> Printf.sprintf "%s: %s" address (why e)

let with_permissions permissions f =
  let before = Unix.umask (lnot permissions land 0o777) in
  Fun.protect ~finally:(fun () -> ignore (Unix.umask before)) f

let socket_file directory port = Printf.sprintf "%s/mongodb-%d.sock" directory port

let start log server ~net (settings : Settings.t) =
  let tls = Option.map Certificates.server settings.tls in
  let say ?severity id message fields = Log.say log ?severity "NETWORK" id ~context:"listener" message fields in
  let on (address : Eio.Net.Sockaddr.stream) =
    (* nobody listens between the two ends of a socket in the file system *)
    let plain_too = match (address, settings.tls) with `Unix _, _ -> true | `Tcp _, Some tls -> tls.plain_too | `Tcp _, None -> false in
    let named address = [ ("address", String (Burrow_server.shown address)) ] in
    match Burrow_server.listen server ~net ?tls ~plain_too address with
    | reached -> say 23015 "Listening on" (named reached); Some reached
    | exception ((Unix.Unix_error _ | Eio.Io _) as e) ->
      if system_error e <> Some EAFNOSUPPORT then
        (let shown = Burrow_server.shown address in
         raise (Impossible { said = Printf.sprintf "%s :: caused by :: setup bind :: caused by :: %s" shown (why e); plain = in_plain_words shown e }));
      say ~severity:Warning 2 "This machine has no addresses of this kind" (named address);
      None
  in
  (* if the system chooses a port, it does so once *)
  let host port name =
    if name.[0] = '/' then begin ignore (on (`Unix name)); port end
    else
      match Burrow_server.addresses net name ~port with
      | address :: _ -> ( match on address with Some (`Tcp (_, port)) -> port | _ -> port)
      | [] -> say ~severity:Warning 23021 "Unable to resolve the address of a host" [ ("host", String name) ]; port
  in
  let port = List.fold_left host settings.port settings.hosts in
  let file (directory, permissions) = with_permissions permissions (fun () -> ignore (on (`Unix (socket_file directory port)))) in
  Option.iter file settings.socket;
  say 23016 "Waiting for connections" [ ("port", Int port); ("ssl", String (if tls = None then "off" else "on")) ];
  port
