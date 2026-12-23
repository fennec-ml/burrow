(* A program that encrypts names two files, and hears which of them is wrong. *)
open Support

let file text =
  let path = Filename.temp_file "burrow" ".pem" in
  at_exit (fun () -> Sys.remove path);
  Out_channel.with_open_bin path (fun out -> output_string out text);
  path

(* a certificate, and its key *)
let made () =
  Mirage_crypto_rng_unix.use_default ();
  let key = X509.Private_key.generate `P256 and day = 86_400. in
  let at days = Option.get (Ptime.of_float_s (Unix.gettimeofday () +. (days *. day))) in
  let request = Result.get_ok (X509.Signing_request.create [] key) in
  let certificate = Result.get_ok (X509.Signing_request.sign request ~valid_from:(at (-1.)) ~valid_until:(at 1.) key []) in
  (file (X509.Certificate.encode_pem certificate), file (X509.Private_key.encode_pem key))

let%test_unit "two files make a server that encrypts" =
  let cert, key = made () and dir = directory () in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env and addr = `Unix (Filename.concat dir "s") in
  Burrow_server.serve ~sw ~net ~addr ~tls:(Burrow_server.tls ~cert ~key) (Burrow.Databases.at ~sw (Filename.concat dir "data"));
  let tls = Result.get_ok (Tls.Config.client ~authenticator:(fun ?ip:_ ~host:_ _ -> Ok None) ()) in
  is "a ping" "ok" (Bson.Float 1.) (Client.run (Client.connect ~sw ~net ~tls addr) ~db:"t" [ ("ping", i 1) ])

let%test_unit "which of them is wrong" =
  let cert, key = made () and _, other = made () in
  let begins text = check_raises text (function Failure why -> String.starts_with ~prefix:text why | _ -> false) in
  begins (key ^ " has no certificate") (fun () -> Burrow_server.tls ~cert:key ~key);
  begins (cert ^ " is not a private key") (fun () -> Burrow_server.tls ~cert ~key:cert);
  begins (Printf.sprintf "the key in %s and the certificate in %s do not go together" other cert) (fun () -> Burrow_server.tls ~cert ~key:other)
