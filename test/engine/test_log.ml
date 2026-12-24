(* The log: what is in it, how far it goes back, and what follows it, which is a replica. *)
open Support

let doc n more = d (("_id", i n) :: more)
let number what expected got = check_eq what ~show:string_of_int ~expected ~got

let show (e : Oplog.entry) =
  let what =
    match e.what with
    | Inserted doc -> "+" ^ Bson.to_string (Codec.decode doc)
    | Replaced doc -> "=" ^ Bson.to_string (Codec.decode doc)
    | Changed delta -> Bson.to_string e.id ^ " " ^ Bson.to_string (Query.Delta.describe delta)
    | Measured rows -> "+" ^ Bson.to_string (Codec.decode rows)
    | Deleted -> "-" ^ Bson.to_string e.id
    | Command what -> fst (List.hd (Bson.fields what))
  in
  Printf.sprintf "%d %s %s" e.lsn e.ns what

let entries what expected got = check_eq what ~show:(String.concat "\n") ~expected ~got:(List.map show got)
let insert db c n = ignore (Engine.insert db c (doc n []))

let%test_unit "what is in it" =
  with_db ~log:logged (fun db ->
      let c = Engine.collection db "t" in
      insert db c 1;
      ignore (Engine.update db c ~multi:false ~upsert:false all (set [ ("n", i 1) ]));
      ignore (Engine.update db c ~multi:false ~upsert:false all (set [ ("n", i 1) ]));
      ignore (Engine.update db c ~multi:false ~upsert:false all (d [ ("m", i 1) ]));
      ignore (Engine.remove db c all);
      index db c [ ("n", up) ];
      (try ignore (Engine.insert db c (d [ ("_id", l []) ])) with Refused.Refused _ -> ());
      entries "the writes that changed something"
        [ "1 t create"; "2 t +{_id: 1}"; "3 t 1 {updatedFields: {n: 1}, removedFields: [], truncatedArrays: []}"; "4 t ={_id: 1, m: 1}"; "5 t -1"; "6 t createIndexes" ]
        (tail db);
      check "to bytes and back" (List.map (fun e -> Oplog.decode (Oplog.encode e)) (tail db) = tail db);
      check "with the collection's UUID" (List.for_all (fun (e : Oplog.entry) -> e.uuid = c.uuid) (tail db));
      check "from the fourth on" (List.length (tail ~after:3 db) = 3 && List.length (tail ~most:1 db) = 1))

let%test_unit "a transaction has one time" =
  with_db ~log:logged (fun db ->
      let c = Engine.collection db "t" and u = Engine.collection db "u" in
      let by = d [ ("txnNumber", i 7) ] in
      let begun = Clock.now () in
      let tx = Engine.begin_txn db in
      Engine.create_collection db ~tx c ();
      ignore (Engine.insert db ~tx c (doc 1 []));
      (try Engine.part tx (fun tx -> ignore (Engine.insert db ~tx c (doc 2 [])); failwith "never mind") with Failure _ -> ());
      Engine.part tx (fun tx -> ignore (Engine.insert db ~tx u (doc 3 [])));
      check "nothing of it before it is committed" (tail db = []);
      let seen = Clock.now () in
      Engine.commit_txn db ~by tx;
      insert db c 4;
      let written = tail db in
      entries "all but the part that was given up" [ "1 t create"; "2 t +{_id: 1}"; "3 u create"; "4 u +{_id: 3}"; "5 t +{_id: 4}" ] written;
      check "one after the other" (List.map (fun (e : Oplog.entry) -> e.index) written = [ 0; 1; 2; 3; 0 ]);
      let times = List.map (fun (e : Oplog.entry) -> e.time) written in
      check "the time when it was committed" (begun < seen && List.for_all (fun time -> time > seen) times && List.length (List.sort_uniq compare times) = 2);
      check "and the client's name for it" (List.map (fun (e : Oplog.entry) -> e.session) written = [ Some by; Some by; Some by; Some by; None ]);
      check "also from its middle on" (tail ~after:2 db = List.tl (List.tl written));
      check "found by its time" (Engine.oplog_transaction db (List.hd times) = Some 1 && Engine.oplog_transaction db seen = None))

let%test_unit "a document as it was is in it for who wants that" =
  with_db ~log:logged (fun db ->
      let c = Engine.collection db "t" and u = Engine.collection db "u" in
      Engine.create_collection db c ~images:true ();
      let change c =
        insert db c 1;
        ignore (Engine.update db c ~multi:false ~upsert:false all (set [ ("n", i 1) ]));
        ignore (Engine.update db c ~multi:false ~upsert:false all (doc 1 []));
        ignore (Engine.remove db c all)
      in
      let before c = List.filter_map (fun (e : Oplog.entry) -> if e.ns = Engine.name c then Option.map Codec.decode e.before else None) (tail db) in
      change c;
      change u;
      check_docs "each time" [ doc 1 []; doc 1 [ ("n", i 1) ]; doc 1 [] ] (before c);
      check_docs "not for the others" [] (before u);
      Engine.modify db c (d [ (Create_options.images, d [ ("enabled", Bool false) ]) ]);
      change c;
      number "or not any more" 3 (List.length (before c)))

let%test_unit "how many bytes" =
  let dir = directory () and text = s (String.make 1000 'x') in
  let write db from n = let c = Engine.collection db "t" in for k = from to from + n - 1 do ignore (Engine.insert db c (doc k [ ("text", text) ])) done in
  let bytes db = List.fold_left (fun n e -> n + String.length (Oplog.encode e)) 0 (tail ~after:(Engine.oplog_first db - 1) db) in
  with_db ~log:{ Oplog.usual with bytes = 200_000 } ~dir (fun db ->
      write db 1 50;
      number "all while there is room" 1 (Engine.oplog_first db);
      write db 51 2000;
      number "the newest" 2051 (Engine.oplog_last db).lsn;
      check "about as much as it may" (bytes db > 100_000 && bytes db < 200_000);
      check "an old one is missed" (Engine.oplog_read db ~after:1 10 = None && Engine.oplog_at db Clock.none = None);
      ignore (Engine.insert db (Engine.collection db "t") (doc 9999 [ ("text", s (String.make 1_000_000 'x')) ]));
      number "the last one always" 2052 (Engine.oplog_last db).lsn;
      check "is there" (List.length (tail ~after:2051 db) = 1));
  with_db ~dir (fun db ->
      check "it is remembered" (Engine.log db = Some { Oplog.usual with bytes = 200_000 });
      write db 3000 1;
      number "and goes on where it was" 2053 (Engine.oplog_last db).lsn)

let%test_unit "how many seconds" =
  with_db ~log:{ Oplog.usual with seconds = 0.2 } (fun db ->
      let c = Engine.collection db "t" in
      for n = 1 to 100 do insert db c n done;
      let last = Engine.oplog_last db in
      Eio_unix.sleep 0.3;
      for n = 101 to 103 do insert db c n done;
      number "the old ones are gone, a part of them with each write" last.lsn (Engine.oplog_first db))

let%test_unit "none, and one from now on" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      insert db c 1;
      check "nobody has asked for one" (Engine.log db = None && Engine.oplog_last db = Oplog.start && tail db = []);
      let before = Clock.now () in
      Engine.keep_log db (Some logged);
      let begun = Engine.oplog_last db in
      check "what was before is not in it" (Engine.oplog_at db before = None && Engine.oplog_read db ~after:0 1 = None);
      check "from now on all is" (Engine.oplog_at db begun.time = Some begun && begun.time > before);
      insert db c 2;
      entries "all" [ "2 t +{_id: 2}" ] (tail ~after:begun.lsn db);
      check "from the same place" (Engine.oplog_at db begun.time = Some begun);
      let last = Engine.oplog_last db in
      Engine.keep_log db (Some { logged with seconds = 1e5 });
      check "another setting changes nothing" (Engine.oplog_last db = last && Engine.oplog_first db = 2);
      Engine.keep_log db None;
      insert db c 3;
      Engine.keep_log db (Some logged);
      insert db c 4;
      check "nobody goes on over what is not there" (Engine.oplog_read db ~after:last.lsn 1 = None);
      entries "and no number is used again" [ "4 t +{_id: 4}" ] (tail ~after:3 db);
      check "nor any time" ((List.hd (tail ~after:3 db)).time > last.time))

let%test_unit "reading it from a place" =
  with_db ~log:logged (fun db ->
      let c = Engine.collection db "t" and u = Engine.collection db "u" in
      let read ?of_ ?bytes ~after most = match Engine.oplog_read db ~after ?of_ ?bytes most with Some found -> found | None -> fail "it was all there" in
      let seen = List.init 5 (fun n -> insert db c n; insert db u n; Engine.oplog_last db) in
      let last = List.nth seen 4 in
      entries "of one collection, and what happens to collections" [ "1 t create"; "2 t +{_id: 0}"; "3 u create"; "5 t +{_id: 1}" ]
        (fst (read ~of_:c ~after:0 6));
      check "and how far that was" (snd (read ~of_:c ~after:0 100) = last);
      check "a few bytes are one entry" (List.length (fst (read ~bytes:1 ~after:0 100)) = 1);
      check "nothing behind the last" (read ~after:last.lsn 100 = ([], last));
      check "every place has its time" (List.for_all (fun (place : Oplog.place) -> Engine.oplog_at db place.time = Some place) seen);
      check "before all of them, and after" (Engine.oplog_at db Clock.none = Some Oplog.start && Engine.oplog_at db max_int = Some last);
      insert db u 9;
      check "over what is about others at once" (read ~of_:c ~after:last.lsn 1 = ([], Engine.oplog_last db)))

let%test_unit "up to when all is there" =
  with_db ~log:logged (fun db ->
      let c = Engine.collection db "t" in
      insert db c 1;
      let last = Engine.oplog_last db in
      let settled () = Engine.oplog_known db ~upto:(Engine.oplog_last db) ~now:(Clock.now ()) in
      let first = settled () in
      check "nothing was written, and time went on" (first > last.time);
      insert db c 2;
      check "what comes is later" ((Engine.oplog_last db).time > first);
      let tx = Engine.begin_txn db in
      ignore (Engine.insert db ~tx c (doc 3 []));
      let second = settled () in
      check "what is not committed yet does not count" (second > first);
      Engine.commit_txn db tx;
      check "for it will be later, too" ((Engine.oplog_last db).time > second))

let%test_unit "who waits for one that is just ending does not wait for the next" =
  with_db ~log:logged (fun db ->
      let c = Engine.collection db "t" and has_ended = ref false and late = ref false in
      let begun, begin_ = Eio.Promise.create () and seen, tell = Eio.Promise.create () in
      let large () =
        let tx = Engine.begin_txn db in
        Eio.Promise.resolve begin_ ();
        ignore (Engine.insert_many db ~tx c (List.init 5000 (fun n -> doc n [ ("text", s (String.make 1000 'x')) ])));
        Engine.commit_txn db tx;
        has_ended := true
      in
      (* it goes on until the other one has seen what it waits for *)
      let long () =
        Eio.Promise.await begun;
        let tx = Engine.begin_txn db in
        ignore (Engine.insert db ~tx c (doc 5000 []));
        Eio.Fiber.first (fun () -> Eio.Promise.await seen) (fun () -> Eio_unix.sleep 10.; late := true);
        Engine.commit_txn db tx
      in
      let wait () =
        let is_ending () = let now = Clock.now () in Engine.oplog_known db ~upto:(Engine.oplog_last db) ~now < now in
        while not (is_ending () || !has_ended) do Eio.Fiber.yield () done;
        (* on a busy machine its end can pass unseen *)
        if not !has_ended then begin
          Engine.settle db (Clock.now ());
          check "it is there" (Engine.count db c (d []) = 5000);
          check "and the next one goes on" (not !late)
        end;
        Eio.Promise.resolve tell ()
      in
      Eio.Fiber.all [ large; long; wait ])

let%test_unit "what a replica knows ends with what it has heard" =
  with_db ~log:logged (fun source ->
      let s = Engine.collection source "t" in
      insert source s 1;
      let dir = directory () in
      Engine.backup source dir;
      let known db = Engine.oplog_known db ~upto:(Engine.oplog_last db) ~now:(Clock.now ()) in
      check "a database knows that nothing came" (known source > (Engine.oplog_last source).time);
      Eio.Switch.run (fun sw ->
          let is_a_copy db = known db = (Engine.oplog_last db).time && Engine.present db = (Engine.oplog_last db).time in
          using ~sw ~dir (fun copy ->
              let r = Replica.create copy in
              check "not a copy" (is_a_copy copy);
              insert source s 2;
              ignore (Replica.step r ~pull:(fun ~after -> Some (tail source ~after)));
              check "whatever it has heard" (is_a_copy copy && (Engine.oplog_last copy).time = (Engine.oplog_last source).time));
          using ~sw ~dir (fun copy ->
              check "also when it is opened again" (is_a_copy copy);
              check "and with another log" (Engine.keep_log copy (Some { logged with seconds = 1e5 }); is_a_copy copy);
              (try Engine.together copy ~alone:true (fun tx -> ignore (Engine.insert copy ~tx (Engine.collection copy "t") (doc 3 [])); raise Exit) with Exit -> ());
              check "what is not done in the end changes nothing" (is_a_copy copy);
              insert copy (Engine.collection copy "t") 3;
              check "with its first own write it is one no more" (not (is_a_copy copy)));
          using ~sw ~dir (fun copy -> check "nor later" (not (is_a_copy copy)));
          using ~sw ~log:logged (fun copy -> Engine.oplog_apply copy (tail source); check "who takes what was written elsewhere is a copy" (is_a_copy copy))))

let%test_unit "times go on, whatever the clock says" =
  let before = Clock.now () in
  let a = Clock.next ~after:Clock.none in
  let ahead = Clock.shift a 1000. in
  check "each is greater" (a > before && Clock.next ~after:Clock.none > a && Clock.next ~after:ahead = ahead + 1);
  check "also when the clock is behind" (Clock.next ~after:Clock.none = ahead + 2 && Clock.now () = ahead + 2);
  check "many at once" (Clock.take 100 ~after:Clock.none = ahead + 102 && Clock.next ~after:Clock.none = ahead + 103);
  check "a second has 2 to the 30 of them" (Clock.parts (Clock.make 5 7) = (5, 7) && Clock.make 6 0 = Clock.make 5 max_int + 1);
  check "as a date" (Clock.milliseconds (Clock.make 5 7_000_000) = 5007L)

let%test_unit "who waits hears of what is written" =
  with_db (fun db ->
      let c = Engine.collection db "t" and other = Engine.collection db "other" and heard = ref 0 and looked = ref 0 in
      let more n () = incr looked; if Engine.count db c all >= n then Some () else None in
      Eio.Fiber.all
        (List.init 3 (fun _ () -> check "in time" (Engine.await db ~of_:c ~seconds:20. (more 3) <> None); incr heard)
        @ [ (fun () -> for n = 1 to 3 do Eio_unix.sleep 0.01; check "not before" (!heard = 0); for k = 1 to 10 do insert db other ((10 * n) + k) done; insert db c n done) ]);
      check "all of them" (!heard = 3);
      check "and nobody looks when it is about others" (!looked <= 3 * 5);
      check "or of anything" (Engine.await db ~seconds:20. (more 3) <> None))

let same what a b =
  let contents db =
    List.map
      (fun name -> let c = Engine.collection db name in (name, Engine.find db c ~sort:(d [ ("_id", up) ]) all, Engine.index_names c, Engine.options c, c.uuid))
      (Engine.collection_names db)
  in
  let stored db = List.map (fun name -> let c = Engine.collection db name in check "it is sound" (Check.is_sound (Engine.check db c)); (Engine.sizes db c).documents) (Engine.collection_names db) in
  check "in as many documents" (stored a = stored b);
  let show l = String.concat "\n" (List.map (fun (n, docs, ix, options, _) -> Printf.sprintf "%s [%s] %s\n%s" n (String.concat "," ix) (Bson.to_string options) (show_docs docs)) l) in
  check_eq what ~show ~expected:(contents a) ~got:(contents b)

let some_of_everything db =
  let c = Engine.collection db "t" and u = Engine.collection db "u" in
  for n = 1 to 40 do ignore (Engine.insert db c (doc n [ ("n", i (n mod 5)); ("tags", l [ i n; i 0 ]) ])) done;
  index db c [ ("n", up) ];
  index ~unique:true db c [ ("tags", up); ("_id", up) ];
  ignore (Engine.update db c ~multi:true ~upsert:false (d [ ("n", i 3) ]) (set [ ("n", i 9) ]));
  ignore (Engine.remove db c (d [ ("n", i 1) ]));
  (try index db c [ ("n", up); ("x", up) ]; index ~unique:true db c [ ("n", down) ] with Refused.Refused (11000, _) -> ());
  Engine.modify db c (d [ ("index", d [ ("name", s "n_1"); ("expireAfterSeconds", Float 1e6); ("hidden", Bson.bool true) ]) ]);
  Engine.set_validation db u (Validation.make ~level:Moderate (d [ ("a", i 1) ]));
  ignore (Engine.insert db u (doc 1 [ ("a", i 1) ]));
  Engine.modify db u (d [ (Create_options.images, d [ ("enabled", Bool true) ]) ]);
  Engine.drop_collection db "gone";
  insert db (Engine.collection db "gone") 1;
  Engine.drop_collection db "gone";
  insert db (Engine.collection db "old") 1;
  insert db (Engine.collection db "new") 2;
  Engine.rename_collection db "old" ~replace:true ~into:"new";
  Engine.drop_index db c ~name:"n_1";
  let series = Engine.collection db "series" in
  let measured n = d [ ("t", Bson.Date (Int64.of_int (n * 60_000))); ("m", i (n mod 3)); ("v", Float (float_of_int n /. 10.)); ("_id", i n) ] in
  Engine.create_collection db series ~storage:(d [ ("wiredTiger", d []) ]) ~kind:(Kind.series ~meta:"m" "t") ();
  List.iter (fun from -> ignore (Engine.insert_many db series (List.init 150 (fun n -> measured (from + n))))) [ 0; 100; 50 ];
  ignore (Engine.update db series ~multi:true ~upsert:false (d [ ("m", i 1) ]) (set [ ("m", i 7) ]));
  ignore (Engine.remove db series (d [ ("v", d [ ("$lt", Bson.Float 3.3) ]) ]))

let%test_unit "a replica that follows from the beginning" =
  let dir = directory () in
  with_db ~log:logged (fun source ->
      some_of_everything source;
      let pull ~after = Option.map fst (Engine.oplog_read source ~after 7) in
      Eio.Switch.run (fun sw ->
          using ~sw ~dir ~log:logged (fun copy ->
              let r = Replica.create copy in
              ignore (Replica.step r ~pull);
              ignore (Replica.step r ~pull);
              number "some of the way" 14 (Replica.last_applied r));
          (* and goes on after a restart *)
          using ~sw ~dir (fun copy ->
              let r = Replica.create copy in
              while Replica.step r ~pull > 0 do () done;
              number "all the way" (Engine.oplog_last source).lsn (Replica.last_applied r);
              same "the same contents" source copy;
              check "the same log, for a replica of the replica" (tail copy = tail source);
              Engine.oplog_apply copy (tail source);
              same "applying it all again changes nothing" source copy;
              check_raises "too late" (( = ) Replica.Too_stale) (fun () -> Replica.step r ~pull:(fun ~after:_ -> None)))))

(* What it did itself would take the numbers of what is still to come. *)
let%test_unit "a replica leaves it to the other database to do something" =
  with_db ~log:logged (fun source ->
      let s = Engine.collection source "t" in
      index ~expire_after:0. source s [ ("at", up) ];
      List.iter (insert source s) (List.init 3000 (( + ) 10));
      let dir = directory () in
      (* the copy is made while an index is, which cannot go on in a transaction of somebody else *)
      let copy () = Engine.together source ~alone:true (fun _ -> Engine.backup source dir) in
      Eio.Fiber.both (fun () -> index source s [ ("n", up); ("_id", down) ]) copy;
      Eio.Switch.run (fun sw ->
          using ~sw ~dir (fun copy ->
              let r = Replica.create copy and c = Engine.collection copy "t" in
              let pull ~after = Some (tail source ~after) in
              let step () = ignore (Replica.step r ~pull); check "the same log" (tail copy = tail source) in
              check "it was not ready yet" (List.length (tail copy) < List.length (tail source));
              step ();
              ignore (Engine.insert source s (doc 1 [ ("at", Bson.Date 0L) ]));
              step ();
              Engine.expire copy;
              check_ids "it is still there" [ "1" ] (Engine.find copy c (d [ ("at", d [ ("$exists", Bson.bool true) ]) ]));
              insert source s 2;
              step ();
              Engine.expire source;
              step ();
              let rec until_ready n = if n > 0 && List.length (Engine.index_names c) < 2 then begin Eio_unix.sleep 0.01; until_ready (n - 1) end in
              until_ready 1000;
              same "the same contents" source copy)))

let%test_unit "observers of a replica hear of it" =
  with_db ~log:logged (fun source ->
      Eio.Switch.run (fun sw ->
          using ~sw ~log:logged (fun copy ->
              let heard = ref [] in
              let c = Engine.collection copy "t" in
              let hear e = heard := e :: !heard in
              ignore (Engine.observe copy c (Backend.query ()) (Observer.by_fields ~added:(fun id _ -> hear ("+" ^ id)) ~changed:(fun id _ _ -> hear ("~" ^ id)) ~removed:(fun id -> hear ("-" ^ id))) : unit -> unit);
              let s = Engine.collection source "t" in
              let r = Replica.create copy in
              let pull ~after = Some (tail source ~after) in
              insert source s 1;
              let go_on () = ignore (Replica.step r ~pull) in
              go_on ();
              ignore (Engine.update source s ~multi:false ~upsert:false all (set [ ("n", i 1) ]));
              go_on ();
              ignore (Engine.remove source s all);
              go_on ();
              check_eq "all of it" ~show:(String.concat " ") ~expected:[ "+1"; "~1"; "-1" ] ~got:(List.rev !heard))))
