(* Who is let in: users that stay, and certificates. *)

open Started

let password = "correct horse"
let create name roles = [ ("createUser", s name); ("pwd", s password); ("roles", Bson.array roles) ]
let role name db = d [ ("role", s name); ("db", s db) ]

let%test_unit "the first user is made from this machine, and stays" =
  let dir = directory () and file = Filename.concat (directory ()) "log" in
  let serving f = serving ~before:[ "--auth"; "--dbpath"; dir ] [] f in
  serving (fun t port ->
      with_client port (fun ask ->
          refused 13 (fun () -> insert ask "shop" [ d [] ]);
          refused 13 (fun () -> ask "admin" (create "app" [ role "readWrite" "shop" ]));
          ignore (ask "admin" (create "ops" [ role "userAdminAnyDatabase" "admin" ]));
          refused 13 (fun () -> ask "admin" (create "second" [])));
      with_client port ~login:("ops", password) (fun ask -> ignore (ask "admin" (create "app" [ role "readWrite" "shop" ])));
      refused 18 (fun () -> with_client port ~login:("ops", "wrong") ignore);
      ends_well t;
      write file (said t));
  check "the log knows of no password" (not (contains password (read file)));
  serving (fun _ port ->
      with_client port ~login:("app", password) (fun ask ->
          is "it writes where it may" (i 1) (get "n" (insert ask "shop" [ d [] ]));
          refused 13 (fun () -> insert ask "other" [ d [] ]);
          refused 13 (fun () -> ask "admin" (create "second" []))));
  let holds text = List.exists (fun file -> contains text (read file)) [ Filename.concat dir "admin/data.mdb" ] in
  check "nor does the disk" (holds "SCRAM-SHA-256" && not (holds password))

(* ---- certificates --------------------------------------------------------------------------------------- *)

let now = Unix.gettimeofday ()
let at days = Option.get (Ptime.of_float_s (now +. (days *. 86400.)))

(* {CN: name} in DER, for x509 has other types for it in each version *)
let subject_of name =
  let is tag parts = let all = String.concat "" parts in Printf.sprintf "%c%c%s" (Char.chr tag) (Char.chr (String.length all)) all in
  let common_name = "\x06\x03\x55\x04\x03" in
  Result.get_ok (X509.Distinguished_name.decode_der (is 0x30 [ is 0x31 [ is 0x30 [ common_name; is 0x0c [ name ] ] ] ]))

(* [by] signs it, or it does so itself *)
let certificate ?by ?extensions name =
  let key = X509.Private_key.generate `P256 and subject = subject_of name in
  let request = Result.get_ok (X509.Signing_request.create subject key) in
  let issuer, signs = Option.value ~default:(subject, key) by in
  let signed = Result.get_ok (X509.Signing_request.sign request ~valid_from:(at (-1.)) ~valid_until:(at 1.) ?extensions signs issuer) in
  (signed, subject, key)

let authority () =
  certificate "the authority" ~extensions:X509.Extension.(singleton Basic_constraints (true, (true, None)) |> add Key_usage (true, [ `Key_cert_sign ]))

let file parts =
  let path = Filename.concat (directory ()) "pem" in
  write path (String.concat "" parts);
  path

let client ?own () = Result.get_ok (Tls.Config.client ~authenticator:(fun ?ip:_ ~host:_ _ -> Ok None) ?certificates:own ())
let alone ask = is "it answers" (Bson.Float 1.) (get "ok" (ask "admin" [ ("ping", i 1) ]))
let fails what f = check_raises what (fun _ -> true) f

let%test_unit "encrypted" =
  Mirage_crypto_rng_unix.use_default ();
  let authority, name, key = authority () in
  let signed name' = certificate ~by:(name, key) name' in
  let server, _, server_key = signed "server" and own, _, own_key = signed "client" and other, _, other_key = certificate "stranger" in
  let both = file [ X509.Certificate.encode_pem server; X509.Private_key.encode_pem server_key ] and signers = file [ X509.Certificate.encode_pem authority ] in
  let required = [ "--memory"; "--tlsMode"; "requireTLS"; "--tlsCertificateKeyFile"; both ] in
  serving required (fun t port ->
      with_client port ~tls:(client ()) alone;
      fails "without encryption" (fun () -> with_client port alone);
      says "which the log explains" "does not speak TLS" (await_line t 6));
  serving (required @ [ "--tlsCAFile"; signers ]) (fun _ port ->
      with_client port ~tls:(client ~own:(`Single ([ own ], own_key)) ()) alone;
      fails "with none" (fun () -> with_client port ~tls:(client ()) alone);
      fails "with that of a stranger" (fun () -> with_client port ~tls:(client ~own:(`Single ([ other ], other_key)) ()) alone));
  serving [ "--memory"; "--tlsMode"; "preferTLS"; "--tlsCertificateKeyFile"; both ] (fun _ port ->
      with_client port alone;
      with_client port ~tls:(client ()) alone)

let%test_unit "the name by which a client calls it" =
  Mirage_crypto_rng_unix.use_default ();
  let address (cert, _, key) =
    let pem = file [ X509.Private_key.encode_pem key; X509.Certificate.encode_pem cert ] in
    let tls = { Burrow_program.Settings.certificate = pem; authorities = None; any_certificate = false; no_certificate = false; plain_too = false; versions = [] } in
    let host, more = Burrow_program.Certificates.address tls ~host:"127.0.0.1" in
    (host, contains pem more)
  in
  let _, name, key = authority () in
  check "is that of its certificate, which nobody else has signed" (address (certificate "db.example.net") = ("db.example.net", true));
  check "or of one that an authority has" (address (certificate ~by:(name, key) "localhost") = ("localhost", false))
