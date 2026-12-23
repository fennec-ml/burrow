open Bson

exception Impossible of string

let system_error = function
  | Unix.Unix_error (e, _, _) | Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (e, _, _)), _) -> Some e
  | _ -> None

(* Not every C library has these words, by which programs know that they have to try another port. *)
let why e = match system_error e with Some EADDRINUSE -> "Address already in use" | Some e -> Unix.error_message e | None -> Printexc.to_string e

let with_permissions permissions f =
  let before = Unix.umask (lnot permissions land 0o777) in
  Fun.protect ~finally:(fun () -> ignore (Unix.umask before)) f

let start log server ~net (settings : Settings.t) =
  let tls = Option.map Certificates.server settings.tls in
  let plain_too = match settings.tls with Some tls -> tls.plain_too | None -> false in
  let say ?severity id message fields = Log.say log ?severity "NETWORK" id ~context:"listener" message fields in
  let on address =
    let named address = [ ("address", String (Burrow_server.shown address)) ] in
    match Burrow_server.listen server ~net ?tls ~plain_too address with
    | reached -> say 23015 "Listening on" (named reached); Some reached
    | exception ((Unix.Unix_error _ | Eio.Io _) as e) ->
      if system_error e <> Some EAFNOSUPPORT then
        raise (Impossible (Printf.sprintf "%s :: caused by :: setup bind :: caused by :: %s" (Burrow_server.shown address) (why e)));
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
  let file (directory, permissions) = with_permissions permissions (fun () -> ignore (on (`Unix (Printf.sprintf "%s/mongodb-%d.sock" directory port)))) in
  Option.iter file settings.socket;
  say 23016 "Waiting for connections" [ ("port", Int port); ("ssl", String (if tls = None then "off" else "on")) ];
  port
