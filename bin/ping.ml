open Burrow_server

let patience = 5.

(* The socket in the file system asks for no certificate. *)
let addresses net (settings : Settings.t) =
  let host = match settings.hosts with "0.0.0.0" :: _ -> "127.0.0.1" | "::" :: _ -> "::1" | host :: _ -> host | [] -> "127.0.0.1" in
  let file (directory, _) = Listening.socket_file directory settings.port in
  let there = List.filter Sys.file_exists (Option.to_list (Option.map file settings.socket)) in
  List.map (fun file -> `Unix file) there @ if host.[0] = '/' then [ `Unix host ] else addresses net host ~port:settings.port

let ask ~sw ~net (settings : Settings.t) (address : Eio.Net.Sockaddr.stream) =
  let tls = match address with `Unix _ -> None | `Tcp _ -> Option.map Certificates.client settings.tls in
  let client = Client.connect ~sw ~net ?tls address in
  ignore (Client.run client ~db:"admin" [ ("ping", Bson.Int 1) ])

let run (settings : Settings.t) =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let asked address =
    match Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) patience (fun () -> Eio.Switch.run (fun sw -> ask ~sw ~net settings address)) with
    | () -> Ok ()
    | exception Eio.Time.Timeout -> Error (address, Printf.sprintf "nothing within %.0f seconds" patience)
    | exception e -> Error (address, Listening.why e)
  in
  let rec first_of = function
    | [] -> prerr_endline "this machine has no such address"; 1
    | address :: rest -> (
      match asked address with
      | Ok () -> print_endline "it answers"; 0
      | Error (address, why) when rest = [] -> Printf.eprintf "no answer from %s: %s\n" (shown address) why; 1
      | Error _ -> first_of rest)
  in
  first_of (addresses net settings)
