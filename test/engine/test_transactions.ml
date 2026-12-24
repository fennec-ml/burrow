(* Sessions, many writers and readers, and what survives a process that is killed. *)
open Support

let doc n more = d (("_id", i n) :: more)
let count what expected got = check_eq what ~show:string_of_int ~expected ~got

let%test_unit "a session sees its own writes, and others only once it is committed" =
  with_docs [ doc 1 [ ("n", i 1) ] ] (fun db c ->
      index db c [ ("n", up) ];
      let tx = Engine.begin_txn db in
      ignore (Engine.insert db ~tx c (doc 2 [ ("n", i 2) ]));
      ignore (Engine.update db ~tx c ~multi:false ~upsert:false (d [ ("_id", i 1) ]) (set [ ("n", i 5) ]));
      let by_n ?tx n = Engine.find db ?tx c (d [ ("n", i n) ]) in
      check_ids "inside, by index" [ "1" ] (by_n ~tx 5);
      check_ids "outside" [] (by_n 5);
      count "inside" 2 (Engine.count db ~tx c all);
      count "outside" 1 (Engine.count db c all);
      check "it is open" (Engine.transaction_held_for db <> None);
      Engine.commit_txn db tx;
      check "it is not" (Engine.transaction_held_for db = None);
      check_ids "now outside too" [ "1" ] (by_n 5))

let%test_unit "an aborted one leaves nothing, in memory neither" =
  with_db (fun db ->
      let c = Engine.collection db "new" and old = Engine.collection db "old" in
      ignore (Engine.insert db old (doc 1 [ ("tags", i 1) ]));
      index db old [ ("tags", up) ];
      let tx = Engine.begin_txn db in
      ignore (Engine.insert db ~tx c (doc 1 []));
      ignore (Engine.insert db ~tx old (doc 2 [ ("tags", l [ i 1; i 2 ]) ]));
      ignore (Engine.insert db ~tx old (d [ ("_id", s (String.make 2000 'x')) ]));
      count "in the new collection" 1 (Engine.count db ~tx c all);
      Engine.abort_txn db tx;
      check "no such collection" (Engine.collection_names db = [ "old" ]);
      count "no document" 1 (Engine.count db old all);
      (* what the index knows of its arrays has to come again *)
      ignore (Engine.insert db old (doc 2 [ ("tags", l [ i 1; i 2 ]) ]));
      check_ids "one entry of two" [ "1"; "2" ] (Engine.find db old (d [ ("tags", d [ ("$gte", i 1) ]) ]));
      ignore (Engine.insert db c (doc 1 []));
      count "the new one again" 1 (Engine.count db c all))

let%test_unit "what a question holds is given back once it is over, and not only at the end of the transaction" =
  with_docs (List.init 500 (fun n -> doc n [ ("tags", l [ i n; i 0 ]) ])) (fun db c ->
      let ask db ?tx c () = ignore (Engine.aggregate db ?tx c [ d [ ("$unwind", s "$tags") ]; d [ ("$limit", i 3) ] ]) in
      let nothing_is_left what ask =
        ask ();
        let held = Store.held () in
        for _ = 1 to 5 do ask () done;
        count what held (Store.held ())
      in
      let tx = Engine.begin_txn db and snapshot = Engine.begin_txn ~snapshot:true db and draft = Engine.draft db in
      nothing_is_left "in a session" (ask db ~tx c);
      nothing_is_left "in a snapshot" (ask db ~tx:snapshot c);
      nothing_is_left "in a draft" (ask draft (Engine.collection draft "t"));
      let asked = ref 0 in
      let others_ask tx () = incr asked; if !asked mod 100 = 1 then ask db ~tx c () in
      List.iter (fun tx -> count "not while somebody is in the middle of another one" 500 (List.length (Engine.find db ~tx ~pace:(others_ask tx) c all))) [ tx; snapshot ];
      check "they were" (!asked > 4);
      Engine.end_draft draft;
      List.iter (Engine.abort_txn db) [ tx; snapshot ])

let%test_unit "some ask in the same transaction at once, and one that is through closes nothing of the others" =
  with_docs (List.init 500 (fun n -> doc n [])) (fun db c ->
      let few_and_many = [ 100; 200; 300; 400; 500 ] in
      let all_have_theirs what db ?tx c =
        let one n = Engine.aggregate_encoded db ?tx ~pace:Eio.Fiber.yield c [ d [ ("$match", d [ ("_id", d [ ("$lt", i n) ]) ]) ] ] in
        let found = Eio.Fiber.List.map (fun n -> List.length (one n)) few_and_many in
        check_eq what ~show:(fun l -> String.concat " " (List.map string_of_int l)) ~expected:few_and_many ~got:found
      in
      let tx = Engine.begin_txn db and snapshot = Engine.begin_txn ~snapshot:true db and draft = Engine.draft db in
      all_have_theirs "in a session" db ~tx c;
      all_have_theirs "in a snapshot" db ~tx:snapshot c;
      all_have_theirs "in a draft" draft (Engine.collection draft "t");
      let held = Store.held () in
      let end_ () = Engine.abort_txn db snapshot in
      count "whoever is in the middle of a snapshot comes to the end of that" 500 (List.length (Engine.find db ~tx:snapshot ~pace:end_ c all));
      count "which holds nothing then" held (Store.held ());
      check_raises "and it is over" (function Invalid_argument _ -> true | _ -> false) (fun () -> ignore (Engine.find db ~tx:snapshot c all));
      Engine.end_draft draft;
      Engine.abort_txn db tx)

let%test_unit "whoever writes in a transaction is alone in it" =
  with_docs (List.init 1000 (fun n -> doc n [])) (fun db c ->
      let misused what f = check_raises what (function Invalid_argument _ -> true | _ -> false) (fun () -> ignore (f ())) in
      let once f = let done_ = ref false in fun () -> if not !done_ then begin done_ := true; f () end in
      let ask db ?tx ?pace c = List.length (Engine.find db ?tx ?pace c all) and insert db ?tx c = Engine.insert db ?tx c (doc 5000 []) in
      let change_all db ?tx ?pace c = (Engine.update db ?tx ?pace c ~multi:true ~upsert:false all (set [ ("n", i 1) ])).matched in
      let each what db ?tx c =
        let in_a_question () =
          misused (what ^ ": a write in the middle of a question") (fun () -> insert db ?tx c);
          count (what ^ ": another question") 1000 (ask db ?tx c)
        and in_a_write () =
          misused (what ^ ": a question in the middle of a write") (fun () -> ask db ?tx c);
          misused (what ^ ": another write") (fun () -> insert db ?tx c)
        in
        count (what ^ ": the question has its answer") 1000 (ask db ?tx c ~pace:(once in_a_question));
        count (what ^ ": the write is done") 1000 (change_all db ?tx c ~pace:(once in_a_write));
        ignore (insert db ?tx c);
        count (what ^ ": and then it goes on") 1001 (ask db ?tx c)
      in
      let tx = Engine.begin_txn db and draft = Engine.draft db in
      each "in a session" db ~tx c;
      each "in a draft" draft (Engine.collection draft "t");
      let in_a_question f = ask db ~tx c ~pace:(once f) in
      count "a part is a write" 1001 (in_a_question (fun () -> misused "it" (fun () -> Engine.part tx ignore)));
      misused "it is over when it is committed" (fun () -> in_a_question (fun () -> misused "a commit" (fun () -> Engine.commit_txn db tx)));
      misused "so is a draft" (fun () -> ask draft (Engine.collection draft "t") ~pace:(once (fun () -> misused "a commit" (Engine.commit_draft draft))));
      let tx = Engine.begin_txn db in
      misused "or if it is given up" (fun () -> ignore (insert db ~tx c); ask db ~tx c ~pace:(once (fun () -> Engine.abort_txn db tx)));
      count "nothing of all that is there" 1000 (ask db c);
      ignore (insert db c);
      count "and all can write" 1001 (ask db c))

let%test_unit "a session that is over is not used again" =
  with_docs [ d [ ("_id", i 1) ] ] (fun db c ->
      let insert ?tx n = ignore (Engine.insert db ?tx c (d [ ("_id", i n) ])) in
      let over what f = check_raises what (function Invalid_argument _ -> true | _ -> false) f in
      let ended ?snapshot end_ = let tx = Engine.begin_txn ?snapshot db in end_ db tx; tx in
      let commit db tx = Engine.commit_txn db tx in
      let committed = ended commit and aborted = ended Engine.abort_txn and read = ended ~snapshot:true commit in
      List.iter (Engine.abort_txn db) [ committed; aborted; read ];
      let open_ = Engine.begin_txn db in
      insert ~tx:open_ 2;
      List.iter
        (fun tx ->
          over "a write" (fun () -> insert ~tx 3);
          over "a second end" (fun () -> Engine.commit_txn db tx);
          over "a read" (fun () -> Engine.count db ~tx c all))
        [ committed; aborted ];
      over "a snapshot" (fun () -> Engine.count db ~tx:read c all);
      Engine.commit_txn db open_;
      insert 4;
      check_ids "the others are as they were" [ "1"; "2"; "4" ] (Engine.find db c all))

let%test_unit "it is closed when nobody uses it any more" =
  eio (fun sw ->
      let db = Engine.open_ ~sw ~durability:No_sync (directory ()) in
      let c = Engine.collection db "t" in
      ignore (Engine.insert_many db c (List.init 5000 (fun n -> d [ ("_id", i n); ("x", i n) ])));
      let begun = Atomic.make 0 in
      let until_closed f = Domain.spawn (fun () -> match while true do f (); Atomic.incr begun done with () -> 0 | exception Engine.Closed -> 1) in
      let read () = check "all of them" (Engine.count db c (d [ ("x", d [ ("$gte", i 0) ]) ]) >= 5000) in
      let ids = Atomic.make 5000 in
      let write () = ignore (Engine.insert db c (d [ ("_id", i (Atomic.fetch_and_add ids 1)) ])) in
      let others = List.map until_closed [ read; read; write ] in
      let snapshot = Engine.begin_txn ~snapshot:true db in
      while Atomic.get begun < 20 do Eio_unix.sleep 0.001 done;
      Engine.close db;
      check "each is told" (List.fold_left (fun n other -> n + Domain.join other) 0 others = 3);
      let closed f = check_raises "closed" (( = ) Engine.Closed) f in
      List.iter closed
        [ (fun () -> ignore (Engine.find db c all)); (fun () -> ignore (Engine.count db ~tx:snapshot c all)); (fun () -> ignore (Engine.begin_txn db));
          (fun () -> ignore (Engine.usage db)); (fun () -> Engine.sync db); (fun () -> Engine.backup db (directory ())); (fun () -> ignore (Engine.oplog_last db)) ];
      Engine.abort_txn db snapshot;
      Engine.close db)

let%test_unit "a transaction that nobody ends is given up with the database" =
  let dir = directory () in
  eio (fun sw ->
      let db = Engine.open_ ~sw ~durability:No_sync dir in
      let c = Engine.collection db "t" in
      ignore (Engine.insert db c (d [ ("_id", i 1) ]));
      ignore (Engine.insert db ~tx:(Engine.begin_txn db) c (d [ ("_id", i 2) ])));
  with_db ~dir (fun db -> check_ids "it left nothing" [ "1" ] (Engine.find db (Engine.collection db "t") all))

exception Mine

(* so many that it takes some turns to look at them, and to bring them into the index *)
let many = List.init 12_000 (fun n -> doc n [ ("x", s (Printf.sprintf "%05d%s" (n * 7919 mod 12_000) (String.make 120 'x'))) ])

let%test_unit "closing gives up a transaction that is still open" =
  let dir = directory () in
  let closed what f = check_raises what (( = ) Engine.Closed) f in
  check_raises "who fails in the middle of it hears why" (( = ) Mine) (fun () ->
      with_db ~dir (fun db ->
          let c = Engine.collection db "t" in
          index db c [ ("x", up) ];
          ignore (Engine.insert db c (doc (-1) []));
          ignore (Engine.insert db ~tx:(Engine.begin_txn db) c (doc (-2) []));
          raise Mine));
  let closes_during what use =
    with_db ~dir (fun db ->
        let c = Engine.collection db "t" and tx = Engine.begin_txn db in
        ignore (Engine.insert_many db ~tx c many);
        Eio.Fiber.both
          (fun () ->
            use db tx c;
            check (what ^ ": it was closed meanwhile") (Engine.is_closed db);
            closed "who writes" (fun () -> Engine.insert db ~tx c (doc (-2) []));
            closed "who reads" (fun () -> Engine.count db ~tx c all);
            closed "a part of it" (fun () -> Engine.part tx ignore);
            closed "who ends it" (fun () -> Engine.commit_txn db tx);
            Engine.abort_txn db tx)
          (fun () -> Engine.close db))
  in
  closes_during "a function" (fun db tx c ->
      Engine.part tx (fun tx ->
          Eio_unix.sleep 0.002;
          ignore (Engine.insert db ~tx c (doc (-2) []))));
  closes_during "a long call" (fun db tx c -> count "all of them" 12_001 (Engine.count db ~tx ~pace:Eio.Fiber.yield c (d [ ("y", Bson.Null) ])));
  closes_during "a large one" (fun db tx c -> count "one of them" 1 (List.length (Engine.find db ~tx ~hint:"x_1" ~limit:1 c all)));
  with_db ~dir (fun db -> check_ids "nothing of them is there" [ "-1" ] (Engine.find db (Engine.collection db "t") all));
  with_docs many (fun db c ->
      let at = Engine.begin_txn ~snapshot:true db in
      let its () = Engine.count db ~tx:at ~pace:Eio.Fiber.yield c (d [ ("y", Bson.Null) ]) in
      Eio.Fiber.both
        (fun () -> count "who is in the middle of a snapshot comes to its end" (List.length many) (its ()); closed "and reads no more" its)
        (fun () ->
          Engine.create_collection db (Engine.collection db "other") ();
          Engine.close db))

let%test_unit "closing waits for a transaction that ends by itself" =
  let dir = directory () in
  let closes_during n write =
    with_db ~dir (fun db ->
        let c = Engine.collection db "t" in
        let slowly tx =
          ignore (Engine.insert db ~tx c (doc n []));
          Eio_unix.sleep 0.002;
          check "it was closed meanwhile" (Engine.is_closed db);
          count "it still reads" n (Engine.count db ~tx c all);
          ignore (Engine.insert db ~tx c (doc (n + 1) []))
        in
        Eio.Fiber.both (fun () -> write db slowly) (fun () -> Engine.close db))
  in
  closes_during 1 (fun db f -> Engine.together db f);
  closes_during 3 (fun db f ->
      let tx = Engine.begin_txn ~awaited:true db in
      f tx;
      Engine.commit_txn db tx);
  with_db ~dir (fun db -> check_ids "all is there" [ "1"; "2"; "3"; "4" ] (Engine.find db (Engine.collection db "t") all))

let%test_unit "a refused write does not end the session" =
  with_docs [ doc 1 [] ] (fun db c ->
      let tx = Engine.begin_txn db in
      ignore (Engine.insert db ~tx c (doc 2 []));
      refused 11000 (fun () -> Engine.insert db ~tx c (doc 1 []));
      ignore (Engine.insert db ~tx c (doc 3 []));
      Engine.commit_txn db tx;
      check_ids "all but the refused" [ "1"; "2"; "3" ] (Engine.find db c all))

let%test_unit "many fibers write and read at once" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      index db c [ ("f", up) ];
      Eio.Fiber.all
        (List.init 16 (fun f () ->
             for n = 0 to 49 do
               ignore (Engine.insert db c (doc ((100 * f) + n) [ ("f", i f); ("hits", i 0) ]));
               count "its own so far" (n + 1) (Engine.count db c (d [ ("f", i f) ]))
             done));
      count "all" 800 (Engine.count db c all);
      Eio.Fiber.all (List.init 50 (fun _ () -> ignore (Engine.update db c ~multi:false ~upsert:false (d [ ("_id", i 0) ]) (d [ ("$inc", d [ ("hits", i 1) ]) ]))));
      check "no increment is lost" (Engine.find_one db c (d [ ("_id", i 0) ]) = Some (doc 0 [ ("f", i 0); ("hits", i 50) ])))

let%test_unit "readers in other domains while the catalog changes" =
  with_docs (List.init 300 (fun n -> doc n [ ("n", i (n mod 10)) ])) (fun db c ->
      let stop = Atomic.make false and wrong = Atomic.make 0 in
      let reader () =
        while not (Atomic.get stop) do
          if List.length (Engine.find db c (d [ ("n", i 3) ])) <> 30 then Atomic.incr wrong
        done
      in
      let readers = List.init 2 (fun _ -> Domain.spawn reader) in
      for _ = 1 to 30 do
        index db c [ ("n", up) ];
        index ~unique:true db c [ ("n", up); ("_id", up) ];
        List.iter (fun name -> Engine.drop_index db c ~name) (Engine.index_names c)
      done;
      Atomic.set stop true;
      Eio_unix.run_in_systhread (fun () -> List.iter Domain.join readers);
      count "wrong answers" 0 (Atomic.get wrong);
      let writer f = Domain.spawn (fun () -> for n = 0 to 99 do ignore (Engine.insert db c (d [ ("w", i ((100 * f) + n)) ])) done) in
      let writers = List.init 2 writer in
      Eio_unix.run_in_systhread (fun () -> List.iter Domain.join writers);
      count "written from there" 200 (Engine.count db c (d [ ("w", d [ ("$gte", i 0) ]) ])))

let%test_unit "a snapshot stays as it was, and stops nobody" =
  with_docs [ doc 1 []; doc 2 [] ] (fun db c ->
      let at = Engine.begin_txn ~snapshot:true db in
      ignore (Engine.insert db c (doc 3 []));
      ignore (Engine.remove db c (d [ ("_id", i 1) ]));
      check_ids "as it was" [ "1"; "2" ] (Engine.find db ~tx:at c all);
      check_ids "as it is" [ "2"; "3" ] (Engine.find db c all);
      let cursor = Engine.cursor db c all in
      check_ids "in parts" [ "1" ] (Engine.next ~tx:at cursor 1);
      check_ids "as well" [ "2" ] (Engine.next ~tx:at cursor 5);
      refused 20 (fun () -> Engine.insert db ~tx:at c (doc 4 []));
      let cursor = Engine.cursor db ~tx:at c all in
      check_ids "a part of it" [ "1" ] (Engine.next ~tx:at cursor 1);
      let its_indexes ?tx () = List.length (Engine.indexes ?tx c) in
      index db c [ ("n", up) ];
      check "an index is nothing to it" (its_indexes () = 1 && its_indexes ~tx:at () = 0);
      check_ids "and it goes on" [ "1"; "2" ] (Engine.find db ~tx:at c (d [ ("n", d [ ("$exists", Bool false) ]) ]));
      Engine.drop_collection db (Engine.name c);
      check_ids "the collection is gone" [] (Engine.find db c all);
      check_ids "but not from there" [ "1"; "2" ] (Engine.find db ~tx:at c all);
      check_ids "nor for who has begun" [ "2" ] (Engine.next ~tx:at cursor 5);
      let has_name ?tx () =
        let is_there = Option.is_some (Engine.collection_opt db ?tx (Engine.name c)) in
        check "one that is listed" (is_there = List.mem (Engine.name c) (Engine.collection_names ?tx db));
        is_there
      in
      check "nor is its name" (has_name ~tx:at () && not (has_name ()));
      List.iter (fun n -> ignore (Engine.insert db c (doc n []))) [ 2; 3 ];
      check_ids "nor is another one of this name there" [ "1"; "2" ] (Engine.find db ~tx:at c all);
      Engine.abort_txn db at;
      let at = Engine.begin_txn ~snapshot:true db in
      check_ids "a new one" [ "2"; "3" ] (Engine.find db ~tx:at c all);
      Engine.commit_txn db at;
      (* one that is left open does not keep the database from closing *)
      ignore (Engine.begin_txn ~snapshot:true db))

let%test_unit "a collection of a snapshot says how it was then, and is not changed" =
  with_docs [ doc 1 [] ] (fun db c ->
      index db c [ ("n", up) ];
      let at = Engine.begin_txn ~snapshot:true db in
      Engine.drop_indexes db c;
      let before = Option.get (Engine.collection_opt db ~tx:at (Engine.name c)) in
      check "it had an index" (Engine.index_names before = [ "n_1" ] && Engine.index_names c = []);
      let not_possible what = check_raises what (function Invalid_argument _ -> true | _ -> false) in
      not_possible "another index" (fun () -> index db before [ ("m", up) ]);
      not_possible "none" (fun () -> Engine.drop_index db before ~name:"n_1");
      check "nothing has changed" (Engine.index_names ~unfinished:true c = [] && Check.is_sound (Engine.check db c));
      ignore (Engine.insert db before (doc 2 []));
      check_ids "what is written is in the one that there is now" [ "1"; "2" ] (Engine.find db c all);
      check_ids "and not in that" [ "1" ] (Engine.find db ~tx:at before all);
      Engine.abort_txn db at)

let%test_unit "with no place for another reader a write is done, and once, and a read waits" =
  with_docs [ doc 1 [ ("n", i 0) ] ] (fun db c ->
      let last = ref 0 in
      let stop = Engine.watch db c (function Updated doc -> last := Option.value ~default:0 (Bson.get_int doc "n") | _ -> ()) in
      let too_many = 1030 and there = ref [] in
      Eio.Switch.run (fun sw ->
          for _ = 1 to too_many do Eio.Fiber.fork ~sw (fun () -> let tx = Engine.begin_txn ~snapshot:true db in there := tx :: !there) done;
          let rec until_full before = Eio_unix.sleep 0.005; let now = List.length !there in if now > before then until_full now else now in
          check "some wait" (until_full 0 < too_many);
          let plus () = ignore (Engine.update db c ~multi:false ~upsert:false (d [ ("_id", i 1) ]) (d [ ("$inc", d [ ("n", i 1) ]) ])) in
          Eio.Fiber.all (List.init 5 (fun _ -> plus));
          (* as many as they are in all could not read at a time *)
          let give_up tx = Engine.abort_txn db tx in
          List.iter give_up (take 20 !there);
          there := drop 20 !there;
          check "each write is done once" (Engine.find_one db c (d [ ("_id", i 1) ]) = Some (doc 1 [ ("n", i 5) ]));
          let rec until what is_so tries = if not (is_so ()) then if tries = 0 then fail what else begin Eio_unix.sleep 0.005; until what is_so (tries - 1) end in
          until "it is not told" (fun () -> !last = 5) 2000;
          until "those who waited do not read" (fun () -> List.length !there = too_many - 20) 2000;
          List.iter give_up !there);
      stop ())

let%test_unit "several writes as one, each of which can fail alone" =
  with_docs [ doc 1 [ ("n", i 1) ]; doc 2 [ ("n", i 2) ]; doc 3 [ ("n", i 3) ] ] (fun db c ->
      index ~unique:true db c [ ("n", up) ];
      let add tx = Engine.update db ~tx c ~multi:true ~upsert:false all (d [ ("$inc", d [ ("n", i 1) ]) ]) in
      let more tx =
        ignore (Engine.insert db ~tx c (doc 4 [ ("n", i 10) ]));
        (* it gets as far as the second document *)
        refused 11000 (fun () -> Engine.part tx (fun tx -> ignore (Engine.remove db ~tx c (d [ ("_id", i 3) ])); add tx));
        let index, key = Option.get (Engine.clash tx) in
        check "what was in the way" (index.name = "n_1" && key = [ i 2 ]);
        Engine.part tx (fun tx -> ignore (Engine.insert db ~tx c (doc 5 [ ("n", i 11) ])))
      in
      Engine.together db more;
      check_docs "all but the part that failed"
        [ doc 1 [ ("n", i 1) ]; doc 2 [ ("n", i 2) ]; doc 3 [ ("n", i 3) ]; doc 4 [ ("n", i 10) ]; doc 5 [ ("n", i 11) ] ]
        (Engine.find db c all);
      check_ids "in the index too" [ "4"; "5" ] (Engine.find db c (d [ ("n", d [ ("$gt", i 5) ]) ]));
      check_raises "one that raises" (( = ) Exit) (fun () -> Engine.together db (fun tx -> ignore (Engine.remove db ~tx c all); raise Exit));
      count "writes nothing" 5 (Engine.count db c all);
      let fresh = Engine.collection db "fresh" in
      Engine.together db ~alone:true (fun tx ->
          Engine.create_collection db ~tx fresh ();
          Engine.part tx (fun tx -> ignore (Engine.insert db ~tx fresh (doc 1 []))));
      count "in a collection made there" 1 (Engine.count db fresh all))

(* A program may go on all the same. *)
let%test_unit "what fails in the middle is not committed" =
  let docs = List.init 5 (fun n -> doc n [ ("n", i n) ]) in
  with_docs docs (fun db c ->
      index ~unique:true db c [ ("n", up) ];
      let through what transaction =
        let some tx =
          ignore (Engine.insert db ~tx c (doc 10 [ ("n", i 10) ]));
          (* the second one finds the first in its way *)
          refused 11000 (fun () -> Engine.update db ~tx c ~multi:true ~upsert:false all (set [ ("n", i 9) ]));
          (* and whatever comes next hears the same again *)
          refused 11000 (fun () -> Engine.insert db ~tx c (doc 11 [ ("n", i 11) ]));
          refused 11000 (fun () -> Engine.count db ~tx c all);
          refused 11000 (fun () -> Engine.part tx ignore)
        in
        refused 11000 (fun () -> transaction some);
        check_docs (what ^ " leaves nothing") docs (Engine.find db c all)
      in
      through "one that is ended by hand" (fun some -> let tx = Engine.begin_txn db in some tx; Engine.commit_txn db tx);
      through "a function" (fun some -> Engine.together db some);
      through "one of several databases" (fun some -> Engine.in_all [ db ] (fun tx -> some (tx db)));
      through "a part" (fun some -> Engine.together db (fun tx -> Engine.part tx some)))

let%test_unit "and those that are written together with it do not hear of that" =
  let numbered = List.map (fun n -> doc n [ ("n", i n) ]) in
  let docs = numbered [ 0; 1; 2; 3; 4 ] in
  with_docs docs (fun db c ->
      index ~unique:true db c [ ("n", up) ];
      let insert doc () = Engine.together db (fun tx -> ignore (Engine.insert db ~tx c doc)) in
      let fail tx = refused 11000 (fun () -> Engine.update db ~tx c ~multi:true ~upsert:false all (set [ ("n", i 9) ])) in
      let going_on () = refused 11000 (fun () -> Engine.together db fail) in
      (* they all wait for this one *)
      let tx = Engine.begin_txn db and others = numbered [ 10; 11 ] in
      Eio.Fiber.both
        (fun () -> Eio.Fiber.all (going_on :: List.map insert others))
        (fun () -> Eio.Fiber.yield (); Engine.abort_txn db tx);
      check_docs "theirs is there" (docs @ others) (Engine.find db c all))

let%test_unit "who holds the database can see that others wait" =
  with_docs [ doc 1 [] ] (fun db c ->
      let tx = Engine.begin_txn db in
      check "nobody yet" (not (Engine.others_wait db));
      Eio.Fiber.both
        (fun () -> ignore (Engine.insert db c (doc 2 [])))
        (fun () ->
          Eio.Fiber.yield ();
          check "a write" (Engine.others_wait db);
          Engine.abort_txn db tx);
      check "not any more" (not (Engine.others_wait db));
      let tx = Engine.begin_txn db in
      Eio.Fiber.both
        (fun () -> Engine.abort_txn db (Engine.begin_txn db))
        (fun () ->
          Eio.Fiber.yield ();
          check "a transaction" (Engine.others_wait db);
          Engine.abort_txn db tx);
      count "written meanwhile" 2 (Engine.count db c all))

let%test_unit "whoever asks for much can be paced" =
  with_docs (List.init 100 (fun n -> doc n [ ("n", i (n mod 10)) ])) (fun db c ->
      let steps = ref 0 in
      let pace () = incr steps; if !steps > 50 then raise Exit in
      let stepped what least f = steps := 0; ignore (f ()); check what (!steps >= least) in
      stepped "a scan" 1 (fun () -> Engine.count db ~pace c (d [ ("n", d [ ("$gt", i 1) ]) ]));
      stepped "values" 1 (fun () -> Engine.distinct db ~pace c "n" all);
      stepped "a page" 1 (fun () -> Engine.next_encoded ~pace (Engine.cursor db c all) ~docs:10 ~bytes:max_int);
      stepped "a write" 10 (fun () -> Engine.update db ~pace c ~multi:true ~upsert:false (d [ ("n", i 1) ]) (set [ ("x", i 1) ]));
      let many = [ d [ ("$match", d [ ("_id", i 1) ]) ]; d [ ("$set", d [ ("l", d [ ("$range", l [ i 0; i 1000 ]) ]) ]) ]; d [ ("$unwind", s "$l") ]; d [ ("$match", d [ ("l", i (-1)) ]) ] ] in
      steps := 0;
      check_raises "documents that a stage makes" (( = ) Exit) (fun () -> Engine.aggregate db ~pace c many);
      steps := 0;
      check_raises "a write that is stopped" (( = ) Exit) (fun () -> Engine.remove db ~pace c all);
      count "has not begun" 100 (Engine.count db c all);
      check "without it there is none" (Engine.count db c all = 100 && !steps = 51))

let%test_unit "notes are written with the rest or not at all" =
  let dir = directory () in
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      Engine.note db "a" (Some "1");
      Engine.together db ~alone:true (fun tx -> ignore (Engine.insert db ~tx c (doc 1 [])); Engine.note db ~tx "b" (Some "2"));
      check_raises "given up" (( = ) Exit) (fun () -> Engine.together db (fun tx -> Engine.note db ~tx "a" None; Engine.note db ~tx "c" (Some "3"); raise Exit));
      check "there" (Engine.notes db (fun key v -> Some (key, v)) = [ ("a", "1"); ("b", "2") ]);
      check "none of it is a collection" (Engine.collection_names db = [ "t" ]));
  with_db ~dir (fun db ->
      check "and still" (Engine.noted db "a" = Some "1");
      Engine.note db "a" None;
      check "gone" (Engine.noted db "a" = None))

let%test_unit "variables, and which one is updated" =
  with_docs [ doc 1 [ ("n", i 1) ]; doc 2 [ ("n", i 2) ]; doc 3 [ ("n", i 2) ] ] (fun db c ->
      let vars = Query.Vars.make [ ("x", ref (i 2)); ("NOW", ref (Bson.Date 5L)) ] in
      let same = d [ ("$expr", d [ ("$eq", l [ s "$n"; s "$$x" ]) ]) ] in
      check_docs "in a selector and a projection" [ d [ ("_id", i 2); ("y", i 2) ]; d [ ("_id", i 3); ("y", i 2) ] ]
        (Engine.next (Engine.cursor db ~vars ~fields:(d [ ("y", s "$$x") ]) c same) 10);
      let update ?sort q u = ignore (Engine.update db ~vars c ~multi:false ~upsert:false ?sort q u) in
      update ~sort:(d [ ("_id", down) ]) same (d [ ("$currentDate", d [ ("at", Bson.bool true) ]) ]);
      update (d [ ("_id", i 1) ]) (l [ d [ ("$set", d [ ("x", s "$$x"); ("at", s "$$NOW") ]) ] ]);
      check_docs "in updates"
        [ doc 1 [ ("n", i 1); ("x", i 2); ("at", Date 5L) ]; doc 2 [ ("n", i 2) ]; doc 3 [ ("n", i 2); ("at", Date 5L) ] ]
        (Engine.find db c all);
      count "in a pipeline" 2 (List.length (Engine.aggregate db ~vars c [ d [ ("$match", same) ] ]));
      let _, after, _ = Engine.find_and_modify db ~vars ~upsert:true ~make_id:(fun () -> s "mine") c (d [ ("n", i 7) ]) (`Update (l [ d [ ("$set", d [ ("x", s "$$x") ]) ] ])) in
      check_docs "a new one" [ d [ ("_id", s "mine"); ("n", i 7); ("x", i 2) ] ] (Option.to_list after);
      count "removed" 2 (Engine.remove db ~vars c same))

(* ---- other processes ------------------------------------------------------------------------------- *)

(* Its switch fails when several have just written together, so that the next ones would have gone the same way, or while they do. Some of its fibers have a
   last word, and another domain writes on. *)
let failing dir how =
  let other = ref None in
  let work sw =
    let db = Engine.open_ ~sw ~durability:No_sync dir in
    let c = Engine.collection db "t" in
    let insert n () = ignore (Engine.insert db c (doc n [])) in
    let last_word n () = try Eio.Fiber.await_cancel () with e -> Eio.Cancel.protect (insert n); raise e in
    let rec until_closed n = match insert n () with () -> until_closed (n + 1) | exception Engine.Closed -> () in
    if how = "with another domain" then other := Some (Domain.spawn (fun () -> until_closed 10000));
    (* so many that they are committed in another thread *)
    let fail_in_the_middle () =
      Engine.together db (fun tx -> for n = 2000 to 3999 do ignore (Engine.insert db ~tx c (doc n [])) done; Eio.Switch.fail sw Exit)
    in
    let together () =
      let tx = Engine.begin_txn db in
      let inserts = List.init 5 insert @ if how = "in the middle" then [ fail_in_the_middle ] else [] in
      Eio.Fiber.both (fun () -> Eio.Fiber.all inserts) (fun () -> Eio.Fiber.yield (); Engine.commit_txn db tx);
      Eio.Switch.fail sw Exit
    in
    Eio.Fiber.all (together :: List.init 5 (fun n -> last_word (100 + n)))
  in
  (match eio work with () -> failwith "it did not fail" | exception Exit -> ());
  Option.iter Domain.join !other

let spawn_failing = again "failing" failing

let child dir what =
  eio (fun sw ->
      let db = Engine.open_ ~sw ~durability:(if what = "killed" then Full else No_sync) dir in
      Engine.keep_log db (Some logged);
      let c = Engine.collection db "t" in
      match what with
      | "killed" ->
        (* each number is told once its write has returned *)
        let told = open_out_gen [ Open_append; Open_creat ] 0o600 (Filename.concat dir "told") in
        index db c [ ("n", up) ];
        Eio.Fiber.all
          (List.init 8 (fun f () ->
               let rec go n =
                 ignore (Engine.insert db c (d [ ("_id", i ((n * 8) + f)); ("n", i n); ("x", s (String.make 500 'x')) ]));
                 output_string told (Printf.sprintf "%d\n" ((n * 8) + f));
                 flush told;
                 go (n + 1)
               in
               go 0))
      | "restless" ->
        let n = ref 0 in
        while not (Sys.file_exists (Filename.concat dir "enough")) do
          ignore (Engine.update db c ~multi:false ~upsert:false (d [ ("_id", i (!n + (!n * 7 mod 5000))) ]) (set [ ("n", i !n) ]));
          ignore (Engine.remove db c (d [ ("_id", i !n) ]));
          ignore (Engine.insert db c (d [ ("_id", i (5000 + !n)); ("n", i !n) ]));
          incr n
        done;
        Engine.close db
      | _ ->
        index db c [ ("n", up) ];
        for n = 0 to 199 do ignore (Engine.insert db c (d [ ("_id", s (Printf.sprintf "%s%d" what n)); ("n", i n) ])) done;
        ignore (Engine.insert db (Engine.collection db what) (doc 1 []));
        Engine.close db)

let spawn = again "transactions" child

let%test_unit "a killed process loses nothing that it was told is written" =
  let dir = directory () in
  Unix.mkdir dir 0o700;
  let pid = spawn dir "killed" in
  let told () =
    try In_channel.with_open_bin (Filename.concat dir "told") In_channel.input_all |> String.split_on_char '\n' |> List.filter_map int_of_string_opt
    with Sys_error _ -> []
  in
  let limit = Unix.gettimeofday () +. patience in
  while List.compare_length_with (told ()) 200 < 0 && Unix.gettimeofday () < limit do Unix.sleepf 0.01 done;
  Unix.kill pid Sys.sigkill;
  ignore (ended pid);
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      let ids = told () in
      check "it got somewhere" (List.length ids >= 200);
      List.iter (fun id -> check (Printf.sprintf "%d is there" id) (Engine.find_one db c (d [ ("_id", i id) ]) <> None)) ids;
      let all_docs = Engine.find db c all in
      count "and the index has them all" (List.length all_docs) (Engine.count db c (d [ ("n", d [ ("$gte", i 0) ]) ]));
      count "as has the log" (List.length all_docs) (List.length (List.filter (fun (e : Oplog.entry) -> match e.what with Inserted _ -> true | _ -> false) (tail db))))

let%test_unit "whoever has to write something when its switch has failed still can" =
  let one how =
    let dir = directory () in
    check "it ended well" (ended_in_time (spawn_failing dir how) = WEXITED 0);
    with_db ~dir (fun db ->
        let c = Engine.collection db "t" in
        let are_there what expected ~from ~until =
          count (how ^ ": " ^ what) expected (Engine.count db c (d [ ("_id", d [ ("$gte", i from); ("$lt", i until) ]) ]))
        in
        are_there "those that wrote together" 5 ~from:0 ~until:100;
        are_there "the last words" 5 ~from:100 ~until:200;
        are_there "what was begun" (if how = "in the middle" then 2000 else 0) ~from:2000 ~until:4000)
  in
  List.iter one [ "alone"; "with another domain"; "in the middle" ]

let%test_unit "two processes write to one database" =
  let dir = directory () in
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      check_eq "no indexes yet" ~show:(String.concat ",") ~expected:[] ~got:(Engine.index_names c);
      let pids = List.map (spawn dir) [ "one"; "two" ] in
      for n = 0 to 99 do ignore (Engine.insert db c (doc n [ ("n", i n) ])); Eio.Fiber.yield () done;
      List.iter (fun pid -> check "it ended well" (Eio_unix.run_in_systhread (fun () -> ended pid) = WEXITED 0)) pids;
      count "all documents" 500 (Engine.count db c all);
      count "through the index that another made" 500 (Engine.count db c (d [ ("n", d [ ("$gte", i 0) ]) ]));
      check "it is known here" (Engine.index_names c <> []);
      check "and so are the collections" (Engine.collection_names db = [ "one"; "t"; "two" ]))

let%test_unit "indexes are built while another process writes" =
  let dir = directory () and built = 12 in
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      for n = 0 to 4999 do ignore (Engine.insert db c (d [ ("_id", i n); ("n", i 0) ])) done;
      let pid = spawn dir "restless" in
      Eio.Fiber.both
        (fun () -> check "it ended well" (Eio_unix.run_in_systhread (fun () -> ended pid) = WEXITED 0))
        (fun () ->
          let it_writes () = Engine.count db c (d [ ("_id", d [ ("$gte", i 5000) ]) ]) > 0 in
          while not (it_writes ()) do Eio_unix.sleep 0.001 done;
          for k = 1 to built do index db c [ ("n", up); (Printf.sprintf "x%d" k, up) ] done;
          Out_channel.with_open_bin (Filename.concat dir "enough") ignore));
  eio (fun _ ->
      let store = Store.open_ ~durability:No_sync dir in
      let c = Catalog.collection (Write.open_ ~bell:(Bell.make ()) store).catalog "t" and txn = Store.begin_read store in
      let docs = List.of_seq (Store.entries_of txn (Option.get c.records) Store.everything) in
      count "all are there" built (List.length c.indexes);
      List.iter
        (fun (index : Catalog.index) ->
          let entries (id, bytes) =
            let doc = Codec.decode bytes in
            let e = Index.entries index.spec doc in
            List.map (fun key -> (key ^ id, Index.beside index.spec Own ~id e doc)) e.keys
          in
          check index.spec.name (List.sort compare (List.concat_map entries docs) = List.of_seq (Store.entries_of txn (Catalog.to_write index) Store.everything)))
        c.indexes;
      Store.close store)
