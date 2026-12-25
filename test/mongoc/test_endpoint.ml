(* MongoDB's own C driver as a client of a Burrow: it is a judge of the protocol that does not know us. *)

open Support

let self_signed () =
  Mirage_crypto_rng_unix.use_default ();
  let key = X509.Private_key.generate ~bits:2048 `RSA in
  let request = Result.get_ok (X509.Signing_request.create [] key) in
  let at days = Option.get (Ptime.of_float_s (Unix.gettimeofday () +. (days *. 86400.))) in
  let certificate = Result.get_ok (X509.Signing_request.sign request ~valid_from:(at (-1.)) ~valid_until:(at 1.) key []) in
  Result.get_ok (Tls.Config.server ~certificates:(`Single ([ certificate ], key)) ())

let users = [ Burrow_server.user "ada" ~password:"love lace"; Burrow_server.user "reader" ~password:"pw" ~roles:[ Burrow_server.Role.read "contract" ] ]

let%test_unit "the contract, through the driver" =
  need_ports ();
  within (fun env ->
      Eio.Switch.run @@ fun outer ->
      let port = serve ~env ~sw:outer ~replica_set:(Burrow_server.replica_set "one") () in
      Eio.Switch.run @@ fun sw ->
      let db = Burrow_db.connect ~sw (Printf.sprintf "mongodb://127.0.0.1:%d/contract?replicaSet=one&serverSelectionTimeoutMS=3000" port) in
      Contract.run db ~settle;
      Contract.together db)

let%test_unit "logged in, and without transactions" =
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
      refused 18 (fun () -> Burrow_db.insert stranger (d [])))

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

let%test_unit "a mistake is told with what to do about it" =
  need_ports ();
  within (fun env ->
      Eio.Switch.run @@ fun outer ->
      let encrypts = serve ~env ~sw:outer ~users ~tls:(self_signed ()) () and plain = serve ~env ~sw:outer ~users () in
      let elsewhere = serve ~env ~sw:outer ~users ~replica_set:(Burrow_server.replica_set "one" ~host:"nobody.invalid:27017") () in
      Eio.Switch.run @@ fun sw ->
      (* a machine that has much to do can take longer than a second to say that it does not know a name *)
      let rec says ?(patience = 1000) advice ?(login = "ada:love%20lace") ?(host = "localhost") port options () =
        let db = Burrow_db.connect ~sw (Printf.sprintf "mongodb://%s@%s:%d/s?serverSelectionTimeoutMS=%d%s" login host port patience options) in
        match Burrow_db.count (Burrow_db.collection db "c") (d []) with
        | _ -> fail (options ^ " is no mistake")
        | exception (Burrow_db.Unreachable { why; _ } | Query.Refused.Refused (_, why)) ->
          if patience = 1000 && not (contains why advice) then says ~patience:10_000 advice ~login ~host port options () else check why (contains why advice)
      in
      (* side by side, for each waits a second *)
      Eio.Fiber.all
        [ says "tlsCAFile=" encrypts "&tls=true"; says "tls=true" encrypts ""; says "called by its name" encrypts ~host:"127.0.0.1" "&tls=true";
          says "does not speak TLS" plain "&tls=true"; says "rs.status()" plain "&replicaSet=other"; says "directConnection=true" elsewhere "&replicaSet=one";
          says "authSource=admin" plain ~login:"ada:wrong" "" ])

let%test_unit "as an address says" =
  need_ports ();
  within (fun env ->
      Eio.Switch.run @@ fun outer ->
      let host = Printf.sprintf "ada:love%%20lace@127.0.0.1:%d" (free_port env) in
      let here = Burrow_db.connect ~sw:outer ~net:(Eio.Stdenv.net env) (Printf.sprintf "burrow://%s%s/main?nosync&replicaset=one" host (directory ~sw:outer)) in
      Eio.Switch.run @@ fun sw ->
      let there = Burrow_db.connect ~sw (Printf.sprintf "mongodb://%s/main?authSource=admin&replicaSet=one&serverSelectionTimeoutMS=5000" host) in
      let id = Burrow_db.transaction (fun () -> Burrow_db.insert (Burrow_db.collection there "c") (d [ ("n", i 1) ])) in
      check_eq "what a client writes is in the program's database" ~expected:[ Some id ]
        ~got:(List.map (fun d -> Bson.get_string d "_id") (Burrow_db.find (Burrow_db.collection here "c") (Backend.query ()))))
