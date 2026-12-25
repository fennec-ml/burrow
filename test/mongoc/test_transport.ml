(* What happens on the way to a server: connections that break, are few, or have to be shared. *)

open Support
open Burrow_db

let one name = d [ ("_id", s name) ]
let more n = d [ ("$inc", d [ ("n", i n) ]) ]
let number c name = Option.bind (find_one c (Backend.query ~selector:(one name) ())) (fun d -> Bson.get_int d "n")
let with_options t options = connect ~sw:t.sw (t.uri ^ options)

(* [name] is one of the server's points to fail at, for the next [times] who come there *)
let failing t name ~times data f =
  let point mode data = ignore (t.admin [ ("configureFailPoint", s name); ("mode", mode); ("data", d data) ]) in
  point (d [ ("times", i times) ]) data;
  Fun.protect f ~finally:(fun () -> point (s "off") [])

let commands names more = (("failCommands", Bson.array (List.map s names)) :: more)
let closed = ("closeConnection", Bson.bool true)
let breaking t ?(times = 1) names f = failing t "failCommand" ~times (commands names [ closed ]) f

let unreachable what ~maybe_done f =
  check_raises what (function Unreachable u -> u.maybe_done = maybe_done | _ -> false) f

let%test_unit "a write whose answer is lost is sent again, and done once" =
  on_both (fun t ->
      let c = collection t.db "c" in
      ignore (insert c (d [ ("_id", s "a"); ("n", i 0) ]));
      (* the server does it, and closes the connection instead of answering *)
      let once what f = failing t "onPrimaryTransactionalWrite" ~times:1 [ closed ] (fun () -> check what (f ())) in
      once "update" (fun () -> update c ~multi:false ~upsert:false (one "a") (more 1) = 1);
      check_eq "updated once" ~expected:(Some 1) ~got:(number c "a");
      once "insert" (fun () -> insert c (one "b") = "b");
      once "insert_many" (fun () -> insert_many c [ one "x"; one "y"; one "z" ] = [ "x"; "y"; "z" ]);
      once "remove" (fun () -> (write c [ Remove { selector = one "b"; multi = false } ]).removed = 1);
      once "find_and_update" (fun () -> Option.bind (find_and_update c ~after:true (one "a") (more 1)) (fun d -> Bson.get_int d "n") = Some 2);
      once "several" (fun () ->
          let w = write c [ Update { selector = one "a"; change = more 1; multi = false; upsert = false; filters = [] }; Remove { selector = one "x"; multi = false } ] in
          (w.modified, w.removed) = (1, 1));
      check_eq "all of it once" ~expected:(Some 3, 3) ~got:(number c "a", count c (d [])))

(* So a mongod answers now and then after another one has become the primary. *)
let%test_unit "a write of which the server does not know whether it has done it is sent again" =
  on_both (fun t ->
      let forgets times f = failing t "failCommand" ~times (commands [ "insert" ] [ ("errorCode", i 217) ]) f in
      let c = collection t.db "c" in
      forgets 3 (fun () -> check "it finds out" (insert c (one "a") = "a"));
      let impatient = collection (with_options t "&serverSelectionTimeoutMS=300") "c" in
      forgets 100_000 (fun () -> unreachable "or never does" ~maybe_done:true (fun () -> insert impatient (one "b"))))

let%test_unit "what cannot be sent twice is not, and the program hears that it may be done" =
  on_both (fun t ->
      let c = collection t.db "c" and all = d [] in
      ignore (insert c (one "a"));
      breaking t [ "update" ] (fun () -> unreachable "all of them" ~maybe_done:true (fun () -> update c ~multi:true ~upsert:false all (more 1)));
      let plain = collection (with_options t "&retryWrites=false") "c" in
      breaking t [ "insert" ] (fun () -> unreachable "without retryWrites" ~maybe_done:true (fun () -> insert plain (one "b")));
      let once = collection (with_options t "&retryReads=false") "c" in
      breaking t [ "find" ] (fun () -> unreachable "a read without retryReads" ~maybe_done:true (fun () -> find once (Backend.query ())));
      let away = collection (connect ~sw:t.sw "mongodb://127.0.0.1:1/x?serverSelectionTimeoutMS=100") "c" in
      unreachable "it was not sent" ~maybe_done:false (fun () -> insert away (one "b")))

let%test_unit "a write may take as long as it takes, if only the server lives" =
  on_server (fun t ->
      let soon = "&heartbeatFrequencyMS=500&connectTimeoutMS=1000&serverSelectionTimeoutMS=3000" in
      let c = collection (with_options t soon) "c" in
      ignore (insert c (one "a"));
      let slowly = d [ ("_id", s "a"); ("$where", s "sleep(5000) || true") ] in
      check_eq "updated" ~expected:1 ~got:(update c ~multi:false ~upsert:false slowly (more 1));
      check_eq "once" ~expected:(Some 1) ~got:(number c "a"))

let%test_unit "reads are sent again, and a cursor that broke says so" =
  on_both (fun t ->
      let open_cursors () =
        let rec at d = function [] -> Bson.as_float d | name :: path -> Option.bind (Bson.get d name) (fun d -> at d path) in
        Option.get (at (t.admin [ ("serverStatus", i 1) ]) [ "metrics"; "cursor"; "open"; "total" ])
      in
      let c = collection t.db "c" and before = open_cursors () in
      ignore (insert_many c (List.init 300 (fun n -> d [ ("n", i n) ])));
      breaking t [ "find"; "aggregate"; "distinct" ] (fun () -> check_eq "find" ~expected:300 ~got:(List.length (find c (Backend.query ()))));
      breaking t [ "aggregate" ] (fun () -> check_eq "count" ~expected:300 ~got:(count c (d [])));
      breaking t [ "distinct" ] (fun () -> check_eq "distinct" ~expected:300 ~got:(List.length (distinct c "n" (d []))));
      let some = ref 0 in
      breaking t [ "getMore" ] (fun () ->
          check_raises "getMore" (function Unreachable _ -> true | _ -> false) (fun () -> iter ~size:100 c (Backend.query ()) (fun _ -> incr some)));
      check_eq "what had come was given out" ~expected:100 ~got:!some;
      settle (fun () -> open_cursors () <= before);
      check "the server keeps nothing of it" (open_cursors () <= before))

let%test_unit "a transaction is done once, whatever breaks" =
  on_both (fun t ->
      let c = collection t.db "c" in
      ignore (insert_many c [ one "a"; one "b" ]);
      let both () =
        transaction (fun () ->
            ignore (update c ~multi:false ~upsert:false (one "a") (more 1));
            ignore (update c ~multi:false ~upsert:false (one "b") (more 1)))
      in
      breaking t [ "update" ] both;
      breaking t [ "commitTransaction" ] ~times:2 both;
      (* it is done, but the server cannot say so yet *)
      let shutting = ("writeConcernError", d [ ("code", i 91); ("errmsg", s "shutting down") ]) in
      failing t "failCommand" ~times:1 (commands [ "commitTransaction" ] [ shutting ]) both;
      check_eq "three of them" ~expected:(Some 3, Some 3) ~got:(number c "a", number c "b"))

let%test_unit "transactions of several fibers run at the same time" =
  on_server (fun t ->
      let c = collection t.db "c" in
      (* the first of them would make the collection, and the others would have to wait for that *)
      ignore (insert c (one "first"));
      let here = ref 0 in
      let all, all_here = Eio.Promise.create () in
      let one_of_three n =
        transaction (fun () ->
            ignore (insert c (d [ ("_id", s (string_of_int n)) ]));
            check_eq "it sees its own" ~expected:2 ~got:(count c (d []));
            incr here;
            if !here = 3 then Eio.Promise.resolve all_here ();
            (* nobody goes on before all have written *)
            Eio.Promise.await all)
      in
      Eio.Fiber.List.iter one_of_three [ 1; 2; 3 ];
      check_eq "all" ~expected:4 ~got:(count c (d [])))

let%test_unit "one connection is enough for everybody" =
  on_both (fun t ->
      let c = collection (with_options t "&maxPoolSize=1") "c" in
      ignore (insert_many c (List.init 300 (fun n -> d [ ("n", i n) ])));
      let transfer n =
        transaction (fun () ->
            ignore (insert c (d [ ("_id", s (Printf.sprintf "t%d" n)); ("t", i 1) ]));
            Eio.Fiber.yield ();
            ignore (update c ~multi:false ~upsert:false (one (Printf.sprintf "t%d" n)) (more 1)))
      in
      let inner = ref 0 in
      let read _ = iter ~size:50 c (Backend.query ~selector:(d [ ("n", d [ ("$gte", i 0) ]); ("t", d [ ("$exists", Bson.bool false) ]) ]) ()) (fun _ -> if count c (one "t1") <= 1 then incr inner) in
      Eio.Fiber.all
        [ (fun () -> Eio.Fiber.List.iter transfer (List.init 5 Fun.id)); (fun () -> Eio.Fiber.List.iter read [ 1; 2 ]);
          (fun () -> for n = 1 to 20 do ignore (insert c (d [ ("other", i n) ])) done) ];
      check_eq "all is there" ~expected:(5, 20, 600) ~got:(count c (d [ ("t", i 1); ("n", i 1) ]), count c (d [ ("other", d [ ("$gte", i 1) ]) ]), !inner))

let%test_unit "a fiber that is cancelled does not wait for the server" =
  on_both (fun t ->
      let c = collection t.db "c" in
      ignore (insert c (one "a"));
      let slow = [ ("blockConnection", Bson.bool true); ("blockTimeMS", i 1000) ] in
      failing t "failCommand" ~times:1 (commands [ "find" ] slow) (fun () ->
          let began = Unix.gettimeofday () in
          Eio.Fiber.first (fun () -> ignore (find c (Backend.query ()))) (fun () -> Eio_unix.sleep 0.05);
          check "at once" (Unix.gettimeofday () -. began < 0.5));
      check_eq "and others go on" ~expected:1 ~got:(count c (d [])))

let%test_unit "wherever the address sends reads, a cursor stays at its server, and a transaction with the primary" =
  on_both (fun t ->
      let c = collection (with_options t "&readPreference=secondaryPreferred") "c" in
      ignore (insert_many c (List.init 300 (fun n -> d [ ("n", i n) ])));
      let seen = ref 0 in
      iter ~size:50 c (Backend.query ()) (fun _ -> incr seen);
      check_eq "in parts" ~expected:300 ~got:!seen;
      transaction (fun () ->
          ignore (insert c (one "a"));
          check_eq "in a transaction" ~expected:301 ~got:(count c (d []))))

(* a server before 8.0 has no command for writes of several kinds *)
let%test_unit "writes of several kinds, also where the server has no command for that" =
  on_both (fun t ->
      let c = collection t.db "c" in
      let some =
        [ Backend.Insert (one "a"); Insert (one "b"); Update { selector = d []; change = more 1; multi = true; upsert = false; filters = [] };
          Remove { selector = one "a"; multi = false }; Insert (one "b"); Replace { selector = one "c"; document = d [ ("n", i 5) ]; upsert = true } ]
      in
      let does () =
        ignore (remove c (d []));
        let w = write ~ordered:false c some in
        check_eq "what was done" ~expected:(2, 2, 1, [ (5, s "c") ], [ 4 ])
          ~got:(w.inserted, w.modified, w.removed, w.upserted, List.map fst w.refused);
        check_eq "what is there" ~expected:(Some 1, Some 5, 2) ~got:(number c "b", number c "c", count c (d []))
      in
      does ();
      failing t "failCommand" ~times:1 (commands [ "bulkWrite" ] [ ("errorCode", i 59) ]) does;
      does ())

let%test_unit "more than fits into one command" =
  on_both (fun t ->
      let c = collection t.db "c" in
      check_eq "120 000 at once" ~expected:120_000 ~got:(List.length (insert_many c (List.init 120_000 (fun n -> d [ ("_id", i n) ]))));
      let large n = Backend.Update { selector = d [ ("_id", i n) ]; change = set [ ("large", s (String.make 9_000_000 'x')) ]; multi = false; upsert = false; filters = [] } in
      check_eq "63 MB at once" ~expected:7 ~got:(write c (List.init 7 large)).modified;
      let size = ref 0 in
      iter c (Backend.query ~selector:(d [ ("large", d [ ("$exists", Bson.bool true) ]) ]) ()) (fun d -> size := !size + String.length (Option.get (Bson.get_string d "large")));
      check_eq "and back" ~expected:63_000_000 ~got:!size;
      check_eq "all of them" ~expected:120_000 ~got:(List.length (find c (Backend.query ~fields:(d [ ("_id", i 1) ]) ()))))
