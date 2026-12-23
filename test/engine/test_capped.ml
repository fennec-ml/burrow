(* A capped collection lies in the order in which its documents came, the oldest go as new ones come, and it can be followed. *)
open Support

let doc n = d [ ("_id", i n); ("text", s (String.make 60 'x')) ]
let size = String.length (Codec.encode (doc 0))
let forwards = d [ ("$natural", up) ]
let backwards = d [ ("$natural", down) ]

let with_log ?most ?(bytes = 1_000_000) f =
  with_db (fun db ->
      let c = Engine.collection db "log" in
      Engine.create_collection db c ~kind:(Kind.capped ?most bytes) ();
      f db c (fun ns -> List.iter (fun n -> ignore (Engine.insert db c (doc n))) ns))

let%test_unit "the order is that of the inserts" =
  with_log (fun db c insert ->
      insert [ 3; 1; 2 ];
      check_ids "as they came" [ "3"; "1"; "2" ] (Engine.find db c all);
      check_ids "backwards" [ "2"; "1"; "3" ] (Engine.find db c ~sort:backwards all);
      check_ids "filtered" [ "2"; "1" ] (Engine.find db c ~sort:backwards (d [ ("_id", d [ ("$lt", i 3) ]) ]));
      check_ids "the newest" [ "2" ] (Engine.find db c ~sort:backwards ~limit:1 all);
      check_ids "by id" [ "1"; "2"; "3" ] (Engine.find db c ~sort:(d [ ("_id", up) ]) all);
      check_ids "one" [ "1" ] (Engine.find db c (d [ ("_id", i 1) ]));
      check "its index is not told of" (Engine.index_names c = []);
      check_eq "but used" ~show:Fun.id ~expected:"_id_" ~got:(Option.get (Bson.get_string (Engine.explain db c (d [ ("_id", i 1) ])) "indexName"));
      refused 11000 (fun () -> insert [ 1 ]);
      check_docs "in a pipeline" [ d [ ("_id", i 2) ] ] (Engine.aggregate db ~sort:backwards c [ d [ ("$limit", i 1) ]; d [ ("$project", d [ ("_id", i 1) ]) ] ]))

let%test_unit "many are removed, a part at a time" =
  with_log (fun db c insert ->
      insert (List.init 1000 Fun.id);
      check_eq "but the first ones" ~expected:990 ~got:(Engine.remove db c (d [ ("_id", d [ ("$gte", i 10) ]) ]));
      insert [ 10 ];
      check_ids "in order" (List.init 11 string_of_int) (Engine.find db c all);
      check_eq "all of them" ~expected:11 ~got:(Engine.remove db c all))

let%test_unit "no more documents than it may have" =
  with_log ~most:3 (fun db c insert ->
      index db c [ ("text", up) ];
      insert (List.init 10 Fun.id);
      check_ids "the last three" [ "7"; "8"; "9" ] (Engine.find db c all);
      check_ids "in the index too" [ "7"; "8"; "9" ] (Engine.find db c (d [ ("text", d [ ("$gt", s "") ]) ]));
      check "and by id" (Engine.find db c (d [ ("_id", i 6) ]) = []);
      check "several at once" (List.for_all Result.is_ok (Engine.insert_many db c (List.init 5 (fun n -> doc (20 + n)))));
      check_ids "the last of them" [ "22"; "23"; "24" ] (Engine.find db c all))

let%test_unit "no more bytes than it may have" =
  with_log ~bytes:(4 * size) (fun db c insert ->
      insert (List.init 6 Fun.id);
      check_ids "four fit" [ "2"; "3"; "4"; "5" ] (Engine.find db c all);
      check "room was made" (Engine.remove db c (d [ ("_id", i 4) ]) = 1);
      insert [ 6 ];
      check_ids "nothing had to go" [ "2"; "3"; "5"; "6" ] (Engine.find db c all);
      ignore (Engine.update db c ~multi:false ~upsert:false (d [ ("_id", i 3) ]) (set [ ("text", s (String.make (61 + size) 'y')) ]));
      check_ids "one may grow in its place" [ "2"; "3"; "5"; "6" ] (Engine.find db c all);
      insert [ 7 ];
      check_ids "which counts with the next" [ "5"; "6"; "7" ] (Engine.find db c all);
      ignore (Engine.insert db c (d [ ("_id", i 8); ("text", s (String.make (10 * size) 'z')) ]));
      check_ids "the newest stays, however large" [ "8" ] (Engine.find db c all);
      insert [ 9 ];
      check_ids "until the next" [ "9" ] (Engine.find db c all))

let%test_unit "what was given up was not counted" =
  with_log ~most:3 ~bytes:(10 * size) (fun db c insert ->
      insert [ 1; 2 ];
      let tx = Engine.begin_txn db in
      List.iter (fun n -> ignore (Engine.insert db ~tx c (doc n))) [ 3; 4; 5 ];
      check_ids "inside" [ "3"; "4"; "5" ] (Engine.find db ~tx c all);
      Engine.abort_txn db tx;
      insert [ 6 ];
      check_ids "outside" [ "1"; "2"; "6" ] (Engine.find db c all))

let%test_unit "observers hear of what goes" =
  with_log ~most:2 (fun db c insert ->
      let heard = ref [] in
      let tell what id = heard := (what ^ id) :: !heard in
      let stop =
        Engine.observe db c (Backend.query ()) (Observer.by_fields ~added:(fun id _ -> tell "+" id) ~changed:(fun _ _ _ -> ()) ~removed:(tell "-"))
      in
      insert [ 1; 2; 3 ];
      let told, tell_us = Eio.Promise.create () in
      Engine.fence c (Eio.Promise.resolve tell_us);
      Eio.Promise.await told;
      stop ();
      check_eq "in order" ~show:(String.concat " ") ~expected:[ "+1"; "+2"; "+3"; "-1" ] ~got:(List.rev !heard))

let tailed db c = Engine.cursor db ~sort:forwards ~tail:true c all

let%test_unit "it can be followed" =
  with_log ~most:3 (fun db c insert ->
      check "not from nothing" (let cursor = tailed db c in Engine.next cursor 10 = [] && Engine.at_end cursor);
      insert [ 1; 2 ];
      let cursor = tailed db c in
      check_ids "what is there" [ "1"; "2" ] (Engine.next cursor 10);
      check "no end" (Engine.next cursor 10 = [] && not (Engine.at_end cursor));
      insert [ 3; 4 ];
      check_ids "one of what is new" [ "3" ] (Engine.next cursor 1);
      check_ids "the other" [ "4" ] (Engine.next cursor 10);
      let odd = Engine.cursor db ~sort:forwards ~tail:true ~limit:3 ~skip:1 c (d [ ("_id", d [ ("$mod", l [ i 2; i 0 ]) ]) ]) in
      check_ids "with a filter, passing one over" [ "4" ] (Engine.next odd 10);
      insert [ 5; 6; 7 ];
      refused 136 (fun () -> Engine.next cursor 10);
      check "nothing that it had read is there" (Engine.find db c (d [ ("_id", i 4) ]) = []);
      ignore odd)

let%test_unit "who waits for more is woken by it" =
  with_log (fun db c insert ->
      insert [ 1 ];
      let cursor = tailed db c in
      let look () = match Engine.next cursor 10 with [] -> None | some -> Some (ids some) in
      check "at once" (Engine.await db ~of_:c ~seconds:5. look = Some [ "1" ]);
      let start = Unix.gettimeofday () in
      Eio.Fiber.both
        (fun () -> check "as soon as it is written" (Engine.await db ~of_:c ~seconds:20. look = Some [ "2" ]))
        (fun () -> Eio_unix.sleep 0.05; ignore (Engine.insert db (Engine.collection db "other") (doc 1)); insert [ 2 ]);
      check "not later" (Unix.gettimeofday () -. start < 5.);
      check "nothing comes" (Engine.await db ~of_:c ~seconds:0.05 look = None))

let%test_unit "others limits, for what is written next" =
  with_log ~most:5 (fun db c insert ->
      insert [ 1; 2; 3; 4; 5 ];
      Engine.modify db c (d [ ("cappedMax", i 2) ]);
      check "not yet" (Engine.count db c all = 5);
      insert [ 6 ];
      check_ids "now" [ "5"; "6" ] (Engine.find db c all);
      Engine.modify db c (d [ ("cappedMax", i 0); ("cappedSize", i (3 * size)) ]);
      insert [ 7; 8; 9 ];
      check_ids "by bytes" [ "7"; "8"; "9" ] (Engine.find db c all);
      refused 2 (fun () -> Engine.modify db c (d [ ("cappedSize", i 0) ]));
      refused 72 (fun () -> Engine.modify db (Engine.collection db "other") (d [ ("cappedSize", i 10) ])))

let%test_unit "made of an ordinary one" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      List.iter (fun n -> ignore (Engine.insert db c (doc n))) (List.init 2500 (fun n -> 2499 - n));
      index db c [ ("text", up) ];
      Engine.cap db c ~size:(1200 * size);
      check "those that fit" (Engine.count db c all = 1200);
      check_ids "the last of them" [ "1300" ] (Engine.find db c ~limit:1 all);
      check_ids "backwards" [ "2499" ] (Engine.find db c ~sort:backwards ~limit:1 all);
      check "by id" (List.for_all (fun n -> List.length (Engine.find db c (d [ ("_id", i n) ])) = if n < 1300 then 0 else 1) [ 0; 1299; 1300; 2000; 2499 ]);
      check "without the other index" (Engine.index_names c = []);
      ignore (Engine.insert db c (doc 5));
      check_ids "it goes on" [ "1301" ] (Engine.find db c ~limit:1 all);
      Engine.cap db c ~size:(2 * size);
      check_ids "made smaller" [ "2499"; "5" ] (Engine.find db c all);
      Engine.rename_collection db "t" ~into:"u";
      let u = Engine.collection db "u" in
      ignore (Engine.insert db u (doc 6));
      check_ids "under another name" [ "5"; "6" ] (Engine.find db u all);
      check "which is capped" (match Engine.kind u with Capped _ -> true | _ -> false))

let%test_unit "a replica has the same" =
  with_db ~log:logged (fun db ->
      let c = Engine.collection db "log" in
      Engine.create_collection db c ~kind:(Kind.capped ~most:3 1_000_000) ();
      List.iter (fun n -> ignore (Engine.insert db c (doc n))) [ 5; 4; 3; 2; 1 ];
      ignore (Engine.update db c ~multi:false ~upsert:false (d [ ("_id", i 2) ]) (set [ ("text", s "new") ]));
      with_db ~log:logged (fun copy ->
          Engine.oplog_apply copy (tail db);
          let same = Engine.collection copy "log" in
          check_docs "the documents in the same order" (Engine.find db c all) (Engine.find copy same all);
          check "of the same kind" (Engine.kind same = Engine.kind c);
          ignore (Engine.insert copy same (doc 9));
          check_ids "it goes on by itself" [ "2"; "1"; "9" ] (Engine.find copy same all)))

let () = exit (run ())
