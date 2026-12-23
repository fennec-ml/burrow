(* MongoDB's own C driver as a client of a Burrow: it is a judge of the protocol that does not know us. *)

let serve ~env ~sw ?users ?tls () =
  let port = ref 0 in
  let net = Eio.Stdenv.net env in
  Eio.Switch.run (fun sw ->
      match Eio.Net.listening_addr (Eio.Net.listen ~sw ~backlog:1 net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))) with
      | `Tcp (_, p) -> port := p
      | `Unix _ -> ());
  let dir = Filename.temp_dir "burrow" "" in
  Eio.Switch.on_release sw (fun () -> ignore (Sys.command ("rm -r " ^ Filename.quote dir)));
  Burrow_server.serve ~sw ~net ~addr:(`Tcp (Eio.Net.Ipaddr.V4.loopback, !port)) ?users ?tls (Burrow.Databases.at ~sw ~durability:No_sync dir);
  !port

let self_signed () =
  Mirage_crypto_rng_unix.use_default ();
  let key = X509.Private_key.generate ~bits:2048 `RSA in
  let request = Result.get_ok (X509.Signing_request.create [] key) in
  let at days = Option.get (Ptime.of_float_s (Unix.gettimeofday () +. (days *. 86400.))) in
  let certificate = Result.get_ok (X509.Signing_request.sign request ~valid_from:(at (-1.)) ~valid_until:(at 1.) key []) in
  Result.get_ok (Tls.Config.server ~certificates:(`Single ([ certificate ], key)) ())

let users = [ Burrow_server.user "ada" ~password:"love lace"; Burrow_server.user "reader" ~password:"pw" ~roles:[ Burrow_server.Role.read "contract" ] ]

let%test_unit "the contract, through the driver, logged in" =
  need_ports ();
  within (fun env ->
      Eio.Switch.run @@ fun outer ->
      let port = serve ~env ~sw:outer ~users () in
      (* the clients go first *)
      Eio.Switch.run @@ fun sw ->
      let connect ?(options = "") login = Burrow_db.connect ~sw (Printf.sprintf "mongodb://%s@127.0.0.1:%d/contract?authSource=admin&serverSelectionTimeoutMS=3000%s" login port options) in
      let c = Burrow_db.collection (connect "ada:love%20lace") "c" in
      Contract.without_transactions (connect "ada:love%20lace") ~settle;
      ignore (Burrow_db.insert c (d []));
      let read_only = Burrow_db.collection (connect "reader:pw") "c" in
      check_eq "a reader reads" ~expected:1 ~got:(Burrow_db.count read_only (d []));
      refused 13 (fun () -> Burrow_db.insert read_only (d []));
      let stranger = Burrow_db.collection (connect "ada:wrong") "c" in
      check_raises "a wrong password" (function Client.Unreachable _ -> true | _ -> false) (fun () -> Burrow_db.insert stranger (d [])))

let%test_unit "encrypted" =
  need_ports ();
  within (fun env ->
      Eio.Switch.run @@ fun outer ->
      let port = serve ~env ~sw:outer ~users ~tls:(self_signed ()) () in
      Eio.Switch.run @@ fun sw ->
      (* by name: with OpenSSL the driver sends an address as the name it expects, and ocaml-tls refuses that *)
      let db = Burrow_db.connect ~sw (Printf.sprintf "mongodb://ada:love%%20lace@localhost:%d/s?authSource=admin&tls=true&tlsInsecure=true&serverSelectionTimeoutMS=5000" port) in
      let c = Burrow_db.collection db "c" in
      ignore (Burrow_db.insert c (d [ ("large", s (String.make 1_000_000 'x')) ]));
      check_eq "back" ~expected:[ Some 1_000_000 ]
        ~got:(List.map (fun d -> Option.map String.length (Bson.get_string d "large")) (Burrow_db.find c (Backend.query ()))))

let () = exit (run ())
