(* What one process hears of the writes of another one. *)
open Support

let doc n more = d (("_id", i n) :: more)

(* ---- the other one ----------------------------------------------------------------------------------------- *)

let store dir = Store.open_ ~map_size:(1 lsl 26) ~durability:No_sync dir
let make_file dir name = close_out (open_out (Filename.concat dir name))

let wait_for_file ?(patience = patience) dir name =
  let limit = Unix.gettimeofday () +. patience in
  while not (Sys.file_exists (Filename.concat dir name)) && Unix.gettimeofday () < limit do Unix.sleepf 0.001 done

(* Between two steps it waits until there is a document with their number in "ready". *)
let write dir what =
  eio (fun sw ->
      let db = Engine.open_ ~sw ~durability:(if what = "killed" then Relaxed else No_sync) dir in
      let c = Engine.collection db "t" and ready = Engine.collection db "ready" in
      let wait_for n = check "in time" (Engine.await db ~of_:ready ~seconds:patience (fun () -> Engine.find_one db ready (doc n [])) <> None) in
      (match what with
       | "steps" ->
         wait_for 1;
         ignore (Engine.insert_many db c (List.init 5 (fun n -> doc n [ ("n", i n) ])));
         wait_for 2;
         index db c [ ("n", up) ];
         ignore (Engine.update db c ~multi:false ~upsert:false (doc 1 []) (set [ ("n", i 9) ]));
         let tx = Engine.begin_txn db in
         ignore (Engine.remove db ~tx c (doc 2 []));
         ignore (Engine.insert db ~tx (Engine.collection db "u") (doc 1 []));
         Engine.commit_txn db tx;
         wait_for 3;
         Engine.drop_collection db "t"
       | "drop" -> Engine.drop_collection db "t"
       | "let them expire" -> index ~expire_after:60. db c [ ("at", up) ]
       | "make again" ->
         Engine.drop_collection db "t";
         ignore (Engine.insert_many db c (List.init 5 (fun n -> doc n [])))
       | "a time series" ->
         Engine.drop_collection db "t";
         Engine.create_collection db c ~kind:(Kind.series "at") ();
         ignore (Engine.insert db c (d [ ("at", Bson.Date 0L) ]))
       | "swap" ->
         List.iter (Engine.drop_collection db) [ "t"; "u" ];
         ignore (Engine.insert db (Engine.collection db "u") (doc 21 []));
         ignore (Engine.insert db c (doc 11 []))
       | "more" -> for n = 1 to 20 do ignore (Engine.insert db (Engine.collection db (Printf.sprintf "c%d" n)) (doc n [])) done
       | "fewer" -> for n = 1 to 20 do Engine.drop_collection db (Printf.sprintf "c%d" n) done
       | "many" ->
         for n = 1 to 300 do
           ignore (Engine.insert db c (d [ ("_id", s (Printf.sprintf "%d-%d" (Unix.getpid ()) n)); ("n", i (n mod 3)) ]));
           if n mod 5 = 0 then ignore (Engine.remove db c (d [ ("_id", s (Printf.sprintf "%d-%d" (Unix.getpid ()) (n - 1))) ]));
           if n mod 100 = 0 then ignore (Engine.insert_many db c (List.init 2000 (fun k -> d [ ("n", i (k mod 3)) ])))
         done
       | "holds it" ->
         let fresh = Engine.collection db "new" in
         index db fresh [ ("n", up) ];
         ignore (Engine.insert db fresh (doc 1 [ ("n", i 1) ]));
         let tx = Engine.begin_txn db in
         ignore (Engine.insert db ~tx c (doc 2 []));
         make_file dir "held";
         wait_for_file ~patience:20. dir "enough";
         Engine.commit_txn db tx
       | "never the same" ->
         make_file dir "begun";
         let rec go n =
           if n < 100_000 && not (Sys.file_exists (Filename.concat dir "enough")) then begin
             let c = Engine.collection db (Printf.sprintf "c%d" (n mod 5)) in
             if n mod 2 = 0 then index db c [ ("n", up) ];
             ignore (Engine.insert db c (doc n [ ("n", i (n mod 5)) ]));
             if n mod 3 = 0 then Engine.drop_collection db (Printf.sprintf "c%d" ((n + 2) mod 5));
             go (n + 1)
           end
         in
         go 0
       | _ -> ());
      Engine.close db)

(* This one is not in the middle of a transaction. *)
let give_a_time dir = ignore (Store.give_time (store dir)); make_file dir "given"; wait_for_file dir "seen"

let open_new dir who =
  make_file dir who;
  eio (fun sw ->
      let db = Engine.open_ ~sw ~durability:No_sync ~log:logged dir in
      ignore (Engine.insert db (Engine.collection db "t") (d [ ("_id", s who) ]));
      Engine.close db)

let child dir = function
  | "gives a time" -> give_a_time dir
  | ("one" | "another") as who -> open_new dir who
  | "writes nothing" -> Store.write (store dir) ignore
  | what -> write dir what

let spawn = again "other" child

let with_other dir what f =
  let pid = spawn dir what in
  (try f () with e -> Unix.kill pid Sys.sigkill; ignore (ended pid); raise e);
  check "it ended well" (Eio_unix.run_in_systhread (fun () -> ended pid) = WEXITED 0)

let wait_until what f =
  let limit = Unix.gettimeofday () +. patience in
  while not (f ()) do if Unix.gettimeofday () > limit then fail ("it takes too long: " ^ what); Eio_unix.sleep 0.001 done

(* ---- who waits for it --------------------------------------------------------------------------------------------- *)

let%test_unit "whoever opens it does not wait for who is writing" =
  let dir = directory () in
  let there db = Engine.find db (Engine.collection db "t") all in
  with_db ~dir (fun db -> ignore (Engine.insert db (Engine.collection db "t") (doc 1 [])));
  eio (fun sw ->
      with_other dir "holds it" (fun () ->
          wait_for_file dir "held";
          using ~dir ~sw (fun db -> check_ids "what was there before" [ "1" ] (there db));
          make_file dir "enough"));
  with_db ~dir (fun db -> check_ids "and then all" [ "1"; "2" ] (there db))

let%test_unit "nor does who reads what it has made before" =
  let dir = directory () in
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" and heard = ref 0 in
      ignore (Engine.insert db c (doc 1 []));
      Eio.Switch.run (fun sw ->
          with_other dir "holds it" (fun () ->
              wait_for_file dir "held";
              let fresh = Engine.collection db "new" in
              (* it began to wait before that was known here *)
              let written = Eio.Fiber.fork_promise ~sw (fun () -> Engine.insert db fresh (doc 2 [ ("n", i 2) ])) in
              check_ids "in a collection that is new here" [ "1" ] (Engine.find db fresh (d [ ("n", i 1) ]));
              check "and its index" (Engine.index_names fresh = [ "n_1" ]);
              let snapshot = Engine.begin_txn ~snapshot:true db in
              check_ids "in a snapshot" [ "1" ] (Engine.find db ~tx:snapshot fresh all);
              Engine.abort_txn db snapshot;
              let added _ _ = incr heard and nothing _ = () in
              let stop = Engine.observe db fresh (Backend.query ()) (Observer.by_fields ~added ~changed:(fun _ _ _ -> ()) ~removed:nothing) in
              check_eq "an observer" ~show:string_of_int ~expected:1 ~got:!heard;
              check_ids "that one is still at it" [ "1" ] (Engine.find db c all);
              check "and who writes waits" (not (Eio.Promise.is_resolved written));
              make_file dir "enough";
              ignore (Eio.Promise.await_exn written);
              check_ids "then it is written where that was made" [ "2" ] (Engine.find db fresh (d [ ("n", i 2) ]));
              wait_until "to hear of it" (fun () -> !heard = 2);
              stop ()));
      check_ids "and all of the other one is there" [ "1"; "2" ] (Engine.find db c all))

(* Until the next transaction begins the catalog is another one again. *)
let%test_unit "whoever reads or writes comes to an end though the catalog never stands still" =
  let dir = directory () in
  with_db ~dir (fun db ->
      let its = Array.init 5 (fun k -> Engine.collection db (Printf.sprintf "c%d" k)) and mine = Engine.collection db "mine" in
      let rec look ?(turn = 0) () =
        if turn < 400 then begin
          let k = turn mod 5 in
          let there = Engine.find db its.(k) (if turn mod 2 = 0 then all else d [ ("n", i k) ]) in
          check "each document is in its own collection" (List.for_all (fun doc -> Bson.get_int doc "n" = Some k) there);
          look ~turn:(turn + 1) ()
        end
      in
      with_other dir "never the same" (fun () ->
          wait_for_file dir "begun";
          let others = List.init 2 (fun _ -> Domain.spawn (fun () -> look ())) in
          for n = 1 to 100 do
            ignore (Engine.insert db mine (doc n []));
            if n mod 10 = 0 then ignore (Engine.insert db (Engine.collection db (Printf.sprintf "mine%d" n)) (doc n []))
          done;
          look ();
          Eio_unix.run_in_systhread (fun () -> List.iter Domain.join others);
          make_file dir "enough");
      check_eq "all of it is there" ~show:string_of_int ~expected:100 ~got:(Engine.count db mine all);
      for n = 1 to 10 do check_ids "and there" [ string_of_int (10 * n) ] (Engine.find db (Engine.collection db (Printf.sprintf "mine%d" (10 * n))) all) done)

(* Each of them opens what is there, one table after the other, until there is no room. What it has opened by then is nothing that the next one may lose. *)
let%test_unit "several look for what another one has made, and there is no room for all of it" =
  let dir = directory () in
  eio (fun sw ->
      let db = Engine.open_ ~sw ~durability:No_sync ~max_dbs:12 dir in
      let c = Engine.collection db "t" in
      ignore (Engine.insert db c (doc 1 []));
      with_other dir "more" ignore;
      let once () = match Engine.find db c all with _ -> fail "it cannot know them all" | exception Query.Refused.Refused (264, _) -> () in
      let look () = for _ = 1 to 500 do once () done in
      let others = List.init 3 (fun _ -> Domain.spawn look) in
      Eio_unix.run_in_systhread (fun () -> List.iter Domain.join others);
      look ();
      with_other dir "fewer" ignore;
      check_ids "it goes on when there is" [ "1" ] (Engine.find db c all);
      Engine.close db)

let%test_unit "what expires since another one has said so goes from here, too" =
  let dir = directory () in
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      ignore (Engine.insert db c (doc 1 [ ("at", Date 0L) ]));
      with_other dir "let them expire" ignore;
      Engine.expire db;
      check_eq "also if it has not been asked for anything since" ~show:string_of_int ~expected:1 ~got:(Engine.expired db).documents)

let%test_unit "two who are about to make it at the same moment have one in common" =
  let dir = directory () in
  let store = store dir in
  (* as long as nobody else can write, both see that there is nothing yet, and wait for their turn *)
  let txn = Store.begin_write store in
  let both = List.map (spawn dir) [ "one"; "another" ] in
  List.iter (wait_for_file dir) [ "one"; "another" ];
  Unix.sleepf 0.2;
  Store.abort txn;
  List.iter (fun pid -> check "it ended well" (ended pid = WEXITED 0)) both;
  Store.close store;
  with_db ~dir (fun db ->
      check_ids "what they have written" [ {|"another"|}; {|"one"|} ] (Engine.find db (Engine.collection db "t") all);
      check_eq "that is in the log, and the collection" ~show:string_of_int ~expected:3 ~got:(List.length (tail db)))

(* ---- what is heard here ---------------------------------------------------------------------------------------- *)

let%test_unit "observers hear of each step" =
  let dir = directory () in
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" and ready = Engine.collection db "ready" and heard = ref [] in
      let hear fmt = Printf.ksprintf (fun e -> heard := e :: !heard) fmt in
      let stop =
        Engine.observe db c
          (Backend.query ~selector:(d [ ("n", d [ ("$gte", i 1) ]) ]) ())
          (Observer.by_fields
             ~added:(fun id f -> hear "+%s %s" id (Bson.to_string f))
             ~changed:(fun id f _ -> hear "~%s %s" id (Bson.to_string f))
             ~removed:(fun id -> hear "-%s" id))
      in
      let step n expected =
        heard := [];
        ignore (Engine.insert db ready (doc n []));
        wait_until "to hear of it" (fun () -> List.length !heard >= List.length expected);
        (* what was written by several transactions can come as one change *)
        check_eq (Printf.sprintf "step %d" n) ~show:(String.concat " | ") ~expected ~got:(List.sort compare !heard)
      in
      with_other dir "steps" (fun () ->
          step 1 [ "+1 {n: 1}"; "+2 {n: 2}"; "+3 {n: 3}"; "+4 {n: 4}" ];
          step 2 [ "-2"; "~1 {n: 9}" ];
          check "the index is known" (Engine.index_names c = [ "n_1" ]);
          step 3 [ "-1"; "-3"; "-4" ]);
      stop ())

let%test_unit "nothing is left for an observer of what is a time series now" =
  let dir = directory () in
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" and there = Hashtbl.create 8 in
      ignore (Engine.insert_many db c (List.init 3 (fun n -> doc n [])));
      let changes = Observer.by_fields ~added:(Hashtbl.replace there) ~changed:(fun id f _ -> Hashtbl.replace there id f) ~removed:(Hashtbl.remove there) in
      ignore (Engine.observe db c (Backend.query ()) changes : unit -> unit);
      check_eq "at first" ~show:string_of_int ~expected:3 ~got:(Hashtbl.length there);
      (* no fiber here goes on before all of it has happened *)
      check "it ended well" (ended (spawn dir "a time series") = WEXITED 0);
      wait_until "to hear that they are gone" (fun () -> Hashtbl.length there = 0))

let%test_unit "what is read in parts ends with its collection" =
  List.iter
    (fun what ->
      let dir = directory () in
      with_db ~dir (fun db ->
          let c = Engine.collection db "t" in
          ignore (Engine.insert_many db c (List.init 5 (fun n -> doc n [])));
          let cursor = Engine.cursor db c all in
          check_ids "the first ones" [ "0"; "1" ] (Engine.next cursor 2);
          with_other dir what ignore;
          refused 175 (fun () -> Engine.next cursor 2)))
    [ "drop"; "make again" ]

(* The other process makes "t" and "u" anew, and then each of them has the table that was the other's. [write] has this one read the catalog again. *)
let with_swapped f =
  let dir = directory () in
  with_db ~dir (fun db ->
      let filled name id = let c = Engine.collection db name in ignore (Engine.insert db c (doc id [])); c in
      let t = filled "t" 10 in
      let u = filled "u" 20 in
      let v = filled "v" 30 in
      f db (t, u, v) ~swap:(fun () -> with_other dir "swap" ignore) ~write:(fun () -> ignore (Engine.insert db v (doc 31 []))))

let%test_unit "a snapshot does not take a collection for the one that had its table" =
  with_swapped (fun db (t, u, v) ~swap ~write ->
      let tx = Engine.begin_txn ~snapshot:true db in
      let as_they_were () = List.iter2 (fun c id -> check_ids (Engine.name c) [ id ] (Engine.find db ~tx c all)) [ t; u; v ] [ "10"; "20"; "30" ] in
      as_they_were ();
      swap ();
      as_they_were ();
      write ();
      as_they_were ();
      Engine.abort_txn db tx;
      List.iter2 (fun c id -> check_ids (Engine.name c) [ id ] (Engine.find db c all)) [ t; u ] [ "11"; "21" ])

(* The catalog changes between "v" and "t", as it can whenever who reads lets others go on, or is in another domain. *)
let%test_unit "nor does who is reading meanwhile" =
  with_swapped (fun db (_, _, v) ~swap ~write ->
      let turns = ref 0 and both ?pace () = Engine.aggregate db ?pace v [ d [ ("$unionWith", s "t") ] ] in
      let pace () = incr turns; if !turns = 1 then begin swap (); write () end in
      check_ids "all as it was when it began" [ "30"; "10" ] (both ~pace ());
      check_ids "and as it is now" [ "30"; "31"; "11" ] (both ()))

let%test_unit "all that several processes write is heard by each query" =
  let dir = directory () in
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      let observed selector =
        let there = Hashtbl.create 100 in
        let twice id = if Hashtbl.mem there id then fail (id ^ " is there twice") in
        let missing id = if not (Hashtbl.mem there id) then fail (id ^ " is not there") in
        ignore
          (Engine.observe db c (Backend.query ~selector ())
             (Observer.by_fields
                ~added:(fun id f -> twice id; Hashtbl.replace there id f)
                ~changed:(fun id _ _ -> missing id)
                ~removed:(fun id -> missing id; Hashtbl.remove there id))
            : unit -> unit);
        (selector, there)
      in
      let queries = List.map observed [ all; d [ ("n", i 0) ]; d [ ("n", i 1) ] ] in
      with_other dir "many" (fun () -> with_other dir "many" (fun () -> for n = 1 to 200 do ignore (Engine.insert db c (doc n [ ("n", i (n mod 3)) ])); Eio.Fiber.yield () done));
      List.iter
        (fun (selector, there) ->
          let docs = Engine.find db c selector in
          wait_until "to hear of all" (fun () -> Hashtbl.length there = List.length docs);
          check "the same" (List.for_all (fun doc -> Hashtbl.mem there (Query.Diff.id_to_string (Option.get (Bson.get doc "_id")))) docs))
        queries)

let%test_unit "who waits is woken, and does not look before" =
  let dir = directory () in
  with_db ~log:logged ~dir (fun db ->
      let c = Engine.collection db "t" and ready = Engine.collection db "ready" and looked = ref 0 in
      let there () = incr looked; if Engine.count db c all = 5 then Some () else None in
      with_other dir "steps" (fun () ->
          let waits () =
            check "woken" (Engine.await db ~of_:c ~seconds:patience there <> None);
            check_eq "what it has written is in the log" ~show:string_of_int ~expected:5 ~got:(List.length (List.filter (fun (e : Oplog.entry) -> e.ns = "t" && e.what <> Command (d [ ("create", all) ])) (tail db)))
          in
          Eio.Fiber.both waits (fun () -> Eio_unix.sleep 0.3; ignore (Engine.insert db ready (doc 1 [])));
          (* at first, once it listens, and for the write; a safety look may come between *)
          check_eq "looked" ~show:string_of_int ~expected:3 ~got:(min 3 !looked);
          ignore (Engine.insert_many db ready [ doc 2 []; doc 3 [] ])))

let%test_unit "the store can be closed when somebody is just about to listen" =
  let store = store (directory ()) in
  eio (fun sw ->
      let others = Others.make ~sw store ~heard:ignore in
      Others.listen others;
      Others.stop others;
      Store.close store)

let%test_unit "that a time is being given is over with who gives it, and with nobody else" =
  let dir = directory () in
  let store = store dir in
  let settled () = Store.settle store (Clock.now ()) and ends pid = check "it ended well" (ended pid = WEXITED 0) in
  let other = spawn dir "gives a time" in
  wait_for_file dir "given";
  check "what it writes may be earlier" (not (settled ()));
  make_file dir "seen";
  ends other;
  check "it has gone without writing it" (settled ());
  ignore (Store.give_time store);
  ends (spawn dir "writes nothing");
  check "no other process ends that" (not (settled ()));
  Store.write store ignore;
  check "but a transaction of this one" (settled ());
  Store.close store
