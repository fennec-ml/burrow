(* What an address can say: each of these options does what it is for. *)

open Burrow_db

let with_options t options = connect ~sw:t.sw (t.uri ^ options)
let one name = d [ ("_id", s name) ]
let rec at d = function [] -> Some d | name :: path -> Option.bind (Bson.get d name) (fun d -> at d path)

let%test_unit "how reads are isolated, for queries, transactions and live queries [budget 30s: it starts a mongod]" =
  on_server (fun t ->
      let try_one level =
        let c = collection (with_options t ("&readConcernLevel=" ^ level)) level in
        let seen = ref 0 in
        let h = observe_changes c (Backend.query ()) ~added:(fun _ _ -> incr seen) ~changed:(fun _ _ _ -> ()) ~removed:ignore in
        transaction (fun () -> ignore (insert c (one "a")); check_eq (level ^ ", in a transaction") ~expected:1 ~got:(count c (d [])));
        settle (fun () -> !seen = 1);
        check_eq (level ^ ", live") ~expected:1 ~got:!seen;
        check_eq level ~expected:1 ~got:(List.length (find c (Backend.query ())));
        h.stop ()
      in
      List.iter try_one [ "local"; "majority"; "snapshot" ];
      refused 2 (fun () -> find (collection (with_options t "&readConcernLevel=no") "c") (Backend.query ())))

let%test_unit "one connection, and a change stream has its own [budget 30s: it starts a mongod]" =
  on_server (fun t ->
      let c = collection (with_options t "&maxPoolSize=1&appName=lonely") "c" in
      let seen = ref 0 in
      let h = observe_changes c (Backend.query ()) ~added:(fun _ _ -> incr seen) ~changed:(fun _ _ _ -> ()) ~removed:ignore in
      let began = Unix.gettimeofday () in
      Eio.Fiber.List.iter (fun n -> ignore (insert c (d [ ("n", i n) ]))) (List.init 50 Fun.id);
      (* also beside a transaction that is open *)
      transaction (fun () ->
          ignore (insert c (one "a"));
          ignore (index_names c);
          ensure_index c ~name:"n" ~keys:(d [ ("n", i 1) ]) ~unique:false ~sparse:false);
      settle (fun () -> !seen = 51);
      check_eq "all of them" ~expected:51 ~got:!seen;
      check "nothing waited for the stream" (Unix.gettimeofday () -. began < 2.);
      let mine = d [ ("$currentOp", d [ ("allUsers", Bson.bool true); ("idleConnections", Bson.bool true) ]) ] in
      let ops = t.admin [ ("aggregate", i 1); ("pipeline", Bson.array [ mine; d [ ("$match", d [ ("appName", s "lonely") ]) ] ]); ("cursor", d []) ] in
      let connections = List.sort_uniq compare (List.filter_map (fun op -> Bson.get_string op "client") (Client.list (Option.get (Bson.get ops "cursor")) "firstBatch")) in
      (* and two that look after the server *)
      check_eq "connections, which have the name of the program" ~expected:4 ~got:(List.length connections);
      h.stop ())

let%test_unit "who waits too long for a connection goes without [budget 30s: it starts a mongod]" =
  on_server (fun t ->
      let c = collection (with_options t "&maxPoolSize=1&waitQueueTimeoutMS=100") "c" in
      ignore (insert c (one "a"));
      let slow = [ ("failCommands", Bson.array [ s "insert" ]); ("blockConnection", Bson.bool true); ("blockTimeMS", i 600) ] in
      ignore (t.admin [ ("configureFailPoint", s "failCommand"); ("mode", d [ ("times", i 1) ]); ("data", d slow) ]);
      Eio.Fiber.both
        (fun () -> ignore (insert c (one "b")))
        (fun () -> check_raises "in the queue" (function Unreachable { maybe_done = false; _ } -> true | _ -> false) (fun () -> insert c (one "c")));
      check_eq "the first was slow, and in time all the same" ~expected:2 ~got:(count c (d [])))

let%test_unit "and what it wanted is not done [budget 30s: it starts a mongod]" =
  on_server (fun t ->
      let c = collection (with_options t "&maxPoolSize=2&waitQueueTimeoutMS=1") "c" in
      let write n = match insert c (d [ ("n", i n) ]) with _ -> 1 | exception Unreachable { maybe_done = false; _ } -> 0 in
      let done_ = List.concat (List.init 20 (fun _ -> Eio.Fiber.List.map write (List.init 64 Fun.id))) in
      check "some had to wait" (List.mem 0 done_);
      check_eq "as many as were told so" ~expected:(List.fold_left ( + ) 0 done_) ~got:(count (collection t.db "c") (d [])))

let%test_unit "answers are compressed, with what both know [budget 30s: it starts a mongod]" =
  on_server (fun t ->
      let through_zlib () = Option.bind (at (t.admin [ ("serverStatus", i 1) ]) [ "network"; "compression"; "zlib"; "compressor"; "bytesIn" ]) Bson.as_float in
      let before = through_zlib () in
      let c = collection (with_options t "&compressors=snappy,zstd,zlib") "c" in
      ignore (insert c (d [ ("_id", s "a"); ("large", s (String.make 100_000 'x')) ]));
      check_eq "back" ~expected:1 ~got:(List.length (find c (Backend.query ())));
      check "through zlib" (through_zlib () > Option.map (( +. ) 100_000.) before);
      check_eq "without any" ~expected:1 ~got:(count (collection (with_options t "&compressors=snappy,zstd") "c") (d [])))

let%test_unit "writes that nobody confirms [budget 30s: it starts a mongod]" =
  on_server (fun t ->
      let c = collection (with_options t "&w=0") "c" in
      ignore (insert c (one "a"));
      settle (fun () -> count c (d []) = 1);
      check_eq "it is there" ~expected:1 ~got:(count c (d [])))

let%test_unit "mistakes are told at once" =
  within (fun _ ->
      Eio.Switch.run @@ fun sw ->
      let wrong why options =
        check_raises options (function Invalid_argument said -> contains said why | _ -> false) (fun () -> connect ~sw ("mongodb://me@localhost/x?" ^ options))
      in
      wrong "/no/such/file" "tls=true&tlsCAFile=/no/such/file";
      wrong "/no/such/file" "tls=true&tlsCertificateKeyFile=/no/such/file";
      wrong "Kerberos" "authMechanism=GSSAPI&authSource=$external";
      wrong "maxpoolsize" "maxPoolSize=many";
      let nowhere = "mongodb+srv://no-such-name.invalid/x" in
      check_raises nowhere (function Unreachable { maybe_done = false; _ } -> true | _ -> false) (fun () -> connect ~sw nowhere))

let () = exit (run ())
