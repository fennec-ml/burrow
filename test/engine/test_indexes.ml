(* What indexes refuse, how they come and go, and that they stay with the documents. *)
open Support

let doc n more = d (("_id", i n) :: more)

let%test_unit "unique" =
  with_docs [ doc 1 [ ("u", i 1) ]; doc 2 [ ("u", i 2) ] ] (fun db c ->
      index ~unique:true db c [ ("u", up) ];
      refused 11000 (fun () -> Engine.insert db c (doc 3 [ ("u", i 1) ]));
      refused 11000 (fun () -> Engine.insert db c (doc 3 [ ("u", l [ i 5; i 2 ]) ]));
      check_ids "nothing of them is left" [] (Engine.find db c (d [ ("u", i 5) ]));
      ignore (Engine.insert db c (doc 3 []));
      refused 11000 (fun () -> Engine.insert db c (doc 4 []));
      (* a document may take the value that it gives up *)
      ignore (Engine.update db c ~multi:false ~upsert:false (d [ ("_id", i 1) ]) (set [ ("u", l [ i 1; i 7 ]) ]));
      ignore (Engine.remove db c (d [ ("_id", i 2) ]));
      ignore (Engine.insert db c (doc 5 [ ("u", i 2) ])))

let%test_unit "unique, of long values that differ at the end" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      index ~unique:true db c [ ("u", up) ];
      let long e = s (String.make 5000 'x' ^ e) in
      ignore (Engine.insert db c (doc 1 [ ("u", long "a") ]));
      ignore (Engine.insert db c (doc 2 [ ("u", long "b") ]));
      refused 11000 (fun () -> Engine.insert db c (doc 3 [ ("u", long "a") ]));
      check_ids "found" [ "2" ] (Engine.find db c (d [ ("u", long "b") ])))

let%test_unit "unique and sparse, or only for some" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      index ~unique:true ~sparse:true db c [ ("mail", up) ];
      index ~unique:true ~partial:(d [ ("live", Bool true) ]) db c [ ("nick", up) ];
      List.iter (fun n -> ignore (Engine.insert db c (doc n [ ("nick", s "x") ]))) [ 1; 2; 3 ];
      ignore (Engine.insert db c (doc 4 [ ("mail", s "a"); ("nick", s "x"); ("live", Bool true) ]));
      refused 11000 (fun () -> Engine.insert db c (doc 5 [ ("mail", s "a") ]));
      refused 11000 (fun () -> Engine.update db c ~multi:false ~upsert:false (d [ ("_id", i 1) ]) (set [ ("live", Bool true) ])))

let%test_unit "one that cannot be made is not there" =
  with_docs [ doc 1 [ ("u", i 1); ("p", l []); ("q", l []) ]; doc 2 [ ("u", i 1) ] ] (fun db c ->
      refused 11000 (fun () -> index ~unique:true db c [ ("u", up) ]);
      refused 171 (fun () -> index db c [ ("p", up); ("q", up) ]);
      refused 171 (fun () -> index db c [ ("p.x", up); ("q", up) ]);
      check "none" (Engine.index_names c = []);
      ignore (Engine.insert db c (doc 3 [ ("u", i 1); ("p", l []); ("q", l []) ])))

let%test_unit "declared again" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      let make ?(name = "one") ?(unique = false) keys = Engine.ensure_index db c ~name ~keys:(d keys) ~unique ~sparse:false in
      make [ ("a", up) ];
      make [ ("a", up) ];
      refused 86 (fun () -> make [ ("b", up) ]);
      refused 85 (fun () -> make ~name:"two" [ ("a", up) ]);
      refused 86 (fun () -> make ~unique:true [ ("a", up) ]);
      make ~name:"two" ~unique:true [ ("a", up) ];
      Engine.drop_index db c ~name:"two";
      Engine.drop_index db c ~name:"one";
      Engine.drop_index db c ~name:"one";
      make [ ("b", up) ];
      check "the new one" (Engine.index_names c = [ "one" ]))

let explained db c q name = check_eq "the index in use" ~show:Fun.id ~expected:name ~got:(Option.value ~default:"none" (Bson.get_string (Engine.explain db c q) "indexName"))

let%test_unit "built while others write" =
  let n = 5000 in
  with_docs (List.init n (fun k -> doc k [ ("n", i (k mod 7)) ])) (fun db c ->
      let building = ref true and written = ref 0 in
      Eio.Fiber.both
        (fun () -> index db c [ ("n", up) ]; building := false)
        (fun () ->
          while !building do
            let k = !written in
            incr written;
            ignore (Engine.insert db c (doc (n + k) [ ("n", i 3) ]));
            ignore (Engine.update db c ~multi:false ~upsert:false (d [ ("_id", i (n - 1 - k)) ]) (set [ ("n", i 3) ]));
            ignore (Engine.remove db c (d [ ("_id", i k) ]))
          done);
      check "several came in between" (!written > 1);
      let q = d [ ("n", i 3) ] in
      explained db c q "n_1";
      let by_id = d [ ("_id", up) ] in
      let looked = List.filter (fun x -> Bson.get x "n" = Some (Bson.Int 3)) (Engine.find db c ~sort:by_id all) in
      check_docs "the same documents" looked (Engine.find db c ~sort:by_id q))

let%test_unit "a build that was interrupted is done when the database is opened" =
  let dir = directory () in
  with_db ~dir (fun db -> let c = Engine.collection db "t" in for n = 1 to 50 do ignore (Engine.insert db c (doc n [ ("n", i n) ])) done);
  eio (fun _ ->
      let store = Store.open_ ~durability:No_sync dir in
      let catalog = Catalog.open_ store in
      let work = Catalog.work (Store.begin_write store) in
      ignore (Catalog.add_index catalog work (Catalog.collection catalog "t") (Query.Key.spec ~name:"n_1" (d [ ("n", up) ])) ~ready:false);
      ignore (Store.commit work.txn);
      Store.close store);
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      check_ids "it is right at once" [ "7" ] (Engine.find db c (d [ ("n", i 7) ]));
      while List.length (Engine.indexes c) = 0 do Eio.Fiber.yield () done;
      explained db c (d [ ("n", i 7) ]) "n_1";
      check_ids "and later" [ "7" ] (Engine.find db c (d [ ("n", i 7) ])))

let%test_unit "documents that expire" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      index ~expire_after:60. db c [ ("at", up) ];
      let ago seconds : Bson.t = Date (Int64.of_float ((Unix.gettimeofday () -. seconds) *. 1000.)) in
      let docs = [ doc 1 [ ("at", ago 100.) ]; doc 2 [ ("at", ago 10.) ]; doc 3 []; doc 4 [ ("at", i 0) ]; doc 5 [ ("at", l [ ago 0.; ago 100. ]) ] ] in
      List.iter (fun x -> ignore (Engine.insert db c x)) docs;
      for n = 100 to 2400 do ignore (Engine.insert db c (doc n [ ("at", ago 1000.) ])) done;
      Engine.expire db;
      check_ids "the old ones are gone" [ "2"; "3"; "4" ] (Engine.find db c all))

let%test_unit "when they expire can change" =
  let dir = directory () in
  let ago seconds : Bson.t = Date (Int64.of_float ((Unix.gettimeofday () -. seconds) *. 1000.)) in
  let times c = List.map (fun (k : Query.Key.spec) -> (k.name, k.expire_after)) (Engine.indexes c) in
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      index ~expire_after:3600. db c [ ("at", up) ];
      index ~unique:true db c [ ("made", up) ];
      List.iter (fun n -> ignore (Engine.insert db c (doc n [ ("at", ago (float_of_int (n * 100))); ("made", ago (float_of_int (n * 100))) ]))) [ 1; 2; 3 ];
      Engine.expire db;
      check_ids "none is so old" [ "1"; "2"; "3" ] (Engine.find db c all);
      let expires name seconds = Engine.modify db c (d [ ("index", d [ ("name", s name); ("expireAfterSeconds", Float seconds) ]) ]) in
      expires "at_1" 250.;
      Engine.expire db;
      check_ids "one is now" [ "1"; "2" ] (Engine.find db c all);
      expires "made_1" 150.;
      Engine.expire db;
      check_ids "by an index that had none" [ "1" ] (Engine.find db c all);
      refused 11000 (fun () -> Engine.insert db c (doc 9 [ ("made", Option.get (Bson.get (List.hd (Engine.find db c all)) "made")) ]));
      refused 27 (fun () -> expires "none" 1.));
  with_db ~dir (fun db -> check "and it stays so" (times (Engine.collection db "t") = [ ("at_1", Some 250.); ("made_1", Some 150.) ]))

let%test_unit "a time series: each measurement has its time, and is found by what was measured, until it expires" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      let ago seconds : Bson.t = Date (Int64.of_float ((Unix.gettimeofday () -. seconds) *. 1000.)) in
      Engine.create_collection db c ~kind:(Kind.series ~meta:"of" ~expire_after:60 "at") ();
      List.iter (fun (n, seconds) -> ignore (Engine.insert db c (doc n [ ("at", ago seconds); ("of", s "door") ]))) [ (1, 100.); (2, 50.); (3, 5.) ];
      explained db c (d [ ("of", s "door"); ("at", d [ ("$gt", ago 60.) ]) ]) "of_1_at_1";
      List.iter (fun fields -> refused 2 (fun () -> Engine.insert db c (doc 4 fields))) [ []; [ ("at", i 5) ] ];
      refused 2 (fun () -> Engine.update db c ~multi:true ~upsert:false all (d [ ("$unset", d [ ("at", i 1) ]) ]));
      Engine.expire db;
      check_ids "the old one is gone" [ "2"; "3" ] (Engine.find db c all))

let%test_unit "all of it is there when the database is opened again" =
  let dir = directory () in
  let long = String.make 2000 'x' in
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      index ~unique:true ~sparse:true db c [ ("u", down); ("v.w", up) ];
      index ~expire_after:3600. ~partial:(d [ ("n", d [ ("$gt", i 1) ]) ]) db c [ ("at", up) ];
      index db c [ ("tags", up) ];
      Engine.set_validation db c (Validation.make (d [ ("n", d [ ("$gte", i 0) ]) ]));
      ignore (Engine.insert db c (d [ ("_id", s long); ("n", i 1); ("tags", l [ i 1; i 2 ]); ("u", s long) ])));
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      check "its indexes" (Engine.index_names c = [ "at_1_partial"; "tags_1"; "u_-1_v.w_1" ]);
      check "with their options"
        (List.map (fun (k : Query.Key.spec) -> (k.unique, k.sparse, k.partial <> None, k.expire_after)) (Engine.indexes c)
         = [ (false, false, true, Some 3600.); (false, false, false, None); (true, true, false, None) ]);
      refused 121 (fun () -> Engine.insert db c (doc 1 [ ("n", i (-1)) ]));
      refused 11000 (fun () -> Engine.insert db c (doc 1 [ ("n", i 1); ("u", s long) ]));
      check "one document, once" (List.length (Engine.find db c (d [ ("tags", d [ ("$gt", i 0) ]) ])) = 1);
      check "by its long id" (Engine.count db c (d [ ("_id", s long) ]) = 1))

(* behind the back of the engine *)
let damage dir f =
  let store = Store.open_ ~durability:No_sync dir in
  let txn = Store.begin_write store in
  f (fun name -> Store.db txn name) txn;
  ignore (Store.commit txn);
  Store.close store

let without_first_entry index table txn =
  let first, _ = Option.get (Seq.uncons (Store.entries_of txn (table index) Store.everything)) in
  ignore (Store.del txn (table index) (fst first))

let%test_unit "what a damaged file has wrong is found" =
  let dir = directory () in
  let check what expected =
    with_db ~dir (fun db ->
        let found = Engine.check db (Engine.collection db "t") in
        check_eq what ~show:(String.concat "; ") ~expected ~got:(found.wrong @ List.concat_map (fun (i : Check.index) -> i.wrong) found.indexes))
  in
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      index db c [ ("a", up) ];
      index ~sparse:true db c [ ("b", up) ];
      List.iter (fun n -> ignore (Engine.insert db c (doc n [ ("a", l [ i n; i 7 ]) ]))) [ 1; 2; 3 ]);
  check "nothing" [];
  let entries table = table "idx:1:t:a_1" in
  damage dir (without_first_entry "idx:1:t:a_1");
  check "an entry less" [ "missing entries: 1" ];
  damage dir (fun table txn -> Store.put txn (entries table) "x" "y");
  check "one that nobody wrote" [ "missing entries: 1"; "entries of no document: 1" ];
  damage dir (fun table txn -> Store.put txn (table "rec:t") "z" (Codec.encode (doc 9 [])); Store.put txn (table "rec:t") "zz" "nonsense");
  check "documents" 
    [ "documents that cannot be read: 1"; "documents that do not lie where their _id says: 1"; "missing entries: 2"; "entries of no document: 1" ]

let%test_unit "indexes are made anew from the documents" =
  let dir = directory () in
  let wrong db = List.filter_map (fun (i : Check.index) -> if i.wrong = [] then None else Some i.spec.name) (Engine.check db (Engine.collection db "t")).indexes in
  let are_wrong what expected db = check_eq what ~show:(String.concat ", ") ~expected ~got:(wrong db) in
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      List.iter (fun name -> index db c [ (name, up) ]) [ "a"; "b" ];
      index ~unique:true db c [ ("u", up) ];
      List.iter (fun n -> ignore (Engine.insert db c (doc n [ ("a", i n); ("b", l [ i n; i 7 ]); ("u", i n) ]))) [ 1; 2; 3 ]);
  damage dir (without_first_entry "idx:1:t:a_1");
  damage dir (without_first_entry "idx:1:t:b_1");
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      are_wrong "damaged" [ "a_1"; "b_1" ] db;
      let last = Engine.oplog_lsn db in
      Engine.rebuild_indexes db c (fun spec -> spec.name = "b_1");
      are_wrong "but for that one" [ "a_1" ] db;
      Engine.rebuild_indexes db c (fun _ -> true);
      are_wrong "none" [] db;
      check_docs "found by it again" [ doc 1 [ ("a", i 1); ("b", l [ i 1; i 7 ]); ("u", i 1) ] ] (Engine.find db c (d [ ("a", i 1) ]));
      check "a copy has nothing to do for it" (Engine.oplog_lsn db = last));
  let twin = doc 4 [ ("a", i 4); ("b", i 4); ("u", i 1) ] in
  damage dir (fun table txn -> Store.put txn (table "rec:t") (Query.Key_codec.encode (i 4)) (Codec.encode twin));
  with_db ~dir (fun db ->
      refused 11000 (fun () -> Engine.rebuild_indexes db (Engine.collection db "t") (fun _ -> true));
      are_wrong "all as they were" [ "a_1"; "b_1"; "u_1" ] db)

let () = exit (run ())
