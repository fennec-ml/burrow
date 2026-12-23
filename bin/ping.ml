open Burrow_server

let run (settings : Settings.t) =
  let host = match settings.hosts with "0.0.0.0" :: _ -> "127.0.0.1" | "::" :: _ -> "::1" | host :: _ -> host | [] -> "127.0.0.1" in
  match
    Eio_main.run @@ fun env ->
    Eio.Switch.run @@ fun sw ->
    let net = Eio.Stdenv.net env in
    let address : Eio.Net.Sockaddr.stream = if host.[0] = '/' then `Unix host else List.hd (addresses net host ~port:settings.port) in
    Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 5. (fun () ->
        let client = Client.connect ~sw ~net ?tls:(Option.map Certificates.client settings.tls) address in
        Client.run client ~db:"admin" [ ("ping", Bson.Int 1) ])
  with
  | _ -> print_endline "it answers"; 0
  | exception e -> Printf.eprintf "no answer from %s on port %d: %s\n" host settings.port (Listening.why e); 1
