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

let%test_unit "so many and no more" =
  with_docs [ doc 1 [] ] (fun db c ->
      let spec k = let name = Printf.sprintf "f%d" k in Query.Key.spec ~name (d [ (name, i 1) ]) in
      refused 67 (fun () -> Engine.create_indexes db c (List.init 64 spec));
      check "none of them is there" (Engine.index_names c = []);
      Engine.create_indexes db c (List.init 63 spec);
      Engine.create_indexes db c [ spec 5 ];
      refused 67 (fun () -> Engine.create_indexes db c [ spec 64 ]);
      Engine.drop_index db c ~name:"f5";
      Engine.create_indexes db c [ spec 64 ];
      check "with the one of the _id" (Engine.number_of_indexes c = 64))

let%test_unit "what is refused of a document that is there is shown with all of it" =
  with_docs [ doc 1 [ ("other", i 7); ("p", s "x"); ("a", l [ i 1 ]) ] ] (fun db c ->
      let refused why keys =
        let is_told = function Query.Refused.Refused (_, said) -> said = why | _ -> false in
        check_raises why is_told (fun () -> Engine.create_indexes db c [ Query.Key.of_description (d [ ("key", d keys) ]) ])
      in
      let all = {|{ _id: 1, other: 7, p: "x", a: [ 1 ] }|} in
      refused (Printf.sprintf {|Can't extract geo keys: %s  geo element must be an array or object: p: "x"|} all) [ ("p", s "2dsphere") ];
      refused (Printf.sprintf "geo field only has 1 element :: caused by :: %s" all) [ ("a", s "2d") ];
      check "and there is no index" (Engine.index_names c = []))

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

let%test_unit "with a name as long as a book" =
  let names = List.map (fun (n, last) -> String.make n 'n' ^ last) [ (10, ""); (2000, "a"); (2000, "b"); (20_000, "") ] and dir = directory () in
  let all db = List.sort compare (Engine.index_names (Engine.collection db "t")) in
  with_db ~dir (fun db ->
      let make k name = Engine.ensure_index db (Engine.collection db "t") ~name ~keys:(d [ (Printf.sprintf "f%d" k, up) ]) ~unique:false ~sparse:false in
      List.iteri make names);
  with_db ~dir (fun db ->
      check "all of them are there" (all db = List.sort compare names);
      Engine.drop_index db (Engine.collection db "t") ~name:(List.nth names 1);
      check "all but one" (all db = List.sort compare (List.filteri (fun k _ -> k <> 1) names)))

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
            ignore (Engine.remove db c (d [ ("_id", i k) ]));
            (* as if nothing had been *)
            let tx = Engine.begin_txn db in
            ignore (Engine.update db ~tx c ~multi:true ~upsert:false (d [ ("_id", d [ ("$mod", l [ i 100; i (k mod 100) ]) ]) ]) (set [ ("n", i 9) ]));
            Engine.abort_txn db tx
          done);
      check "several came in between" (!written > 1);
      explained db c (d [ ("n", i 3) ]) "n_1";
      let by_id = d [ ("_id", up) ] in
      let there = Engine.find db c ~sort:by_id all in
      for v = 0 to 9 do
        let looked = List.filter (fun x -> Bson.get x "n" = Some (Bson.Int v)) there in
        check_docs (Printf.sprintf "the same documents with %d" v) looked (Engine.find db c ~sort:by_id (d [ ("n", i v) ]))
      done)

let%test_unit "gathered and sorted, or one after the other" =
  Random.init 1;
  let pick l = List.nth l (Random.int (List.length l)) in
  let rec value depth : Bson.t =
    match Random.int (if depth = 0 then 8 else 11) with
    | 0 -> Null
    | 1 | 2 -> i (Random.int 5)
    | 3 -> Float (float_of_int (Random.int 9) /. 2.)
    | 4 -> Decimal128 (pick [ "0.1"; "3"; "1E+400" ])
    | 5 | 6 -> s (pick [ ""; "a"; "ab"; "a\000b"; "abcdefgh"; "abcdefghi" ])
    | 7 -> s (String.make (1390 + Random.int 20) 'x' ^ pick [ "a"; "b" ])
    | 8 | 9 -> l (List.init (Random.int 4) (fun _ -> value (depth - 1)))
    | _ -> fields (depth - 1)
  and fields depth = d (List.filter_map (fun name -> if Random.bool () then Some (name, value depth) else None) [ "a"; "b" ]) in
  let towns = Random_places.towns 5 in
  let place () =
    let at = Random_places.somewhere towns in
    match Random.int 40 with
    | 0 -> Bson.Null
    | 1 -> d []
    | 2 -> l []
    (* on the border of a cell *)
    | 3 -> Random_places.pair (float (45 * Random.int 5), float (45 * Random.int 3))
    | 4 -> Random_places.place at
    | n -> if n land 1 = 0 then Random_places.point at else Random_places.pair at
  in
  let places n = if n = 700 && Random.int 5 = 0 then [ ("p", s "nowhere") ] else if Random.int 9 = 0 then [] else [ ("p", place ()); ("q", place ()) ] in
  eio (fun _ ->
      let store = Store.open_ ~durability:No_sync (directory ()) in
      let write = Write.open_ ~bell:(Bell.make ()) store in
      let catalog = write.catalog in
      for round = 1 to 30 do
        let w = Catalog.work catalog (Store.begin_write store) in
        let c = Catalog.collection catalog (string_of_int round) in
        let alone n = if n = 700 && round mod 2 = 0 then 1 else n in
        for n = 1 to 700 do ignore (Write.insert write w c (doc n ((("u", i (alone n)) :: Bson.fields (fields 4)) @ places n))) done;
        let build name (keys, sparse, partial) fill =
          let unique = List.mem_assoc "u" keys in
          let index = Catalog.add_index catalog w c (Query.Key.spec ~name ~unique ~sparse ?partial (d keys)) ~ready:false in
          match fill index with
          | () -> Ok (List.of_seq (Store.entries_of w.txn (Catalog.to_read w index) Store.everything), index.arrays, index.cut)
          | exception Refused.Refused (n, _) -> Error n
        in
        let one_by_one index = let rec go from = Option.iter go (Entries.fill catalog w c index ~from ~most:100) in go "" in
        let sorted index = Burrow__Build.(fill ~share:(pick [ 0; 1 lsl 40 ]) write (within w)) c index in
        List.iter
          (fun (what, spec) -> check what (build (what ^ " so") spec sorted = build (what ^ " and so") spec one_by_one))
          [ ("one field", ([ ("a", up) ], false, None));
            ("downwards, in a document", ([ ("a.b", down) ], false, None));
            ("one, sparse", ([ ("a.b", up) ], true, None));
            ("two, sparse", ([ ("a.a", down); ("b.b", up) ], true, None));
            ("three", ([ ("a", up); ("b.a", down); ("b.b.a", up) ], false, None));
            ("a number in the path", ([ ("a.1", up) ], false, None));
            ("a number behind an array", ([ ("a.b.0", up) ], false, None));
            ("unique", ([ ("u", down) ], false, None));
            ("some documents", ([ ("a", up) ], false, Some (d [ ("b", d [ ("$gt", i 1) ]) ])));
            ("places", ([ ("p", s "2dsphere") ], false, None));
            ("places between others", ([ ("a", up); ("p", s "2dsphere"); ("b.b", down) ], true, None));
            ("places in two fields", ([ ("p", s "2dsphere"); ("q", s "2dsphere") ], false, None));
            ("places on a plane", ([ ("p", s "2d"); ("b", down) ], false, Some (d [ ("p", d [ ("$type", s "array") ]) ]))) ];
        List.iter (Catalog.drop_index catalog w c) c.indexes;
        ignore (Store.commit w.txn);
        List.iter (fun after -> after ()) (List.rev w.after)
      done;
      Store.close store)

let sound what db c = check what (Check.is_sound (Engine.check db c))

let%test_unit "one goes and comes back among many writes" =
  with_db (fun db ->
      let c = Engine.collection db "t" and tx = Engine.begin_txn db in
      let insert_from first = for n = first to first + 99 do ignore (Engine.insert db ~tx c (doc n [ ("n", i n) ])) done in
      let make () = Engine.ensure_index db ~tx c ~name:"n_1" ~keys:(d [ ("n", up) ]) ~unique:false ~sparse:false in
      make ();
      insert_from 0;
      Engine.drop_index db ~tx c ~name:"n_1";
      ignore (Engine.remove db ~tx c (d [ ("_id", i 7) ]));
      insert_from 100;
      make ();
      insert_from 200;
      let found = Engine.count db ~tx c (d [ ("n", d [ ("$gte", i 50) ]) ]) in
      Engine.commit_txn db tx;
      check "all of them" (found = 250);
      sound "and no others" db c)

let%test_unit "the last word counts, if one transaction writes a document again and again" =
  with_docs (List.init 20 (fun n -> doc n [ ("n", i 0) ])) (fun db c ->
      index db c [ ("n", up) ];
      Engine.together db (fun tx ->
          for _ = 1 to 5000 do
            ignore (Engine.update db ~tx c ~multi:false ~upsert:false (d [ ("_id", i (Random.int 20)) ]) (set [ ("n", i (Random.int 5)) ]))
          done);
      sound "each lies where its value is now" db c)

let%test_unit "more entries in one transaction than wait for each other" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      index db c [ ("text", up) ];
      let text n = s (Printf.sprintf "%d%s" (n * 7919 mod 15_000) (String.make 1300 'x')) in
      ignore (Engine.insert_many db c (List.init 15_000 (fun n -> doc n [ ("text", text n) ])));
      sound "each is there" db c)

let%test_unit "a build that was interrupted is done when the database is opened" =
  let dir = directory () in
  with_db ~dir (fun db -> let c = Engine.collection db "t" in for n = 1 to 50 do ignore (Engine.insert db c (doc n [ ("n", i n) ])) done);
  eio (fun _ ->
      let store = Store.open_ ~durability:No_sync dir in
      let { Write.catalog; _ } = Write.open_ ~bell:(Bell.make ()) store in
      let work = Catalog.work catalog (Store.begin_write store) in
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

(* They go some at a time, and others can write in between. *)
let%test_unit "no more of them go when nothing says so any more" =
  let left_after change =
    with_db (fun db ->
        let filled name most = let c = Engine.collection db name in ignore (Engine.insert_many db c (List.init most (fun n -> doc n [ ("at", Bson.Date 0L) ]))); c in
        let c = filled "t" 2500 and _ = filled "u" 10 in
        index ~expire_after:60. db c [ ("at", up) ];
        let once_it_has_begun () = while Engine.count db c all = 2500 do Eio.Fiber.yield () done; change db c in
        Eio.Fiber.both (fun () -> Engine.expire db) once_it_has_begun;
        Engine.count db c all)
  in
  check "all of them otherwise" (left_after (fun _ _ -> ()) = 0);
  check "the index is gone" (left_after (fun db c -> Engine.drop_index db c ~name:"at_1") > 0);
  check_eq "another collection has its name" ~show:string_of_int ~expected:10 ~got:(left_after (fun db _ -> Engine.rename_collection db ~replace:true "u" ~into:"t"))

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

let%test_unit "one becomes unique in two steps" =
  let dir = directory () in
  let change db c given = Engine.modify db c (d [ ("index", d [ ("name", s "n_1"); (given, Bson.bool true) ]) ]) in
  let insert db c id n = ignore (Engine.insert db c (doc id [ ("n", i n) ])) in
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      index db c [ ("n", up) ];
      List.iter (fun (id, n) -> insert db c id n) [ (1, 1); (2, 1); (3, 1); (4, 2); (5, 3); (6, 3) ];
      change db c "prepareUnique";
      refused 11000 (fun () -> insert db c 7 2);
      ignore (Engine.update db c ~multi:true ~upsert:false (d [ ("n", i 1) ]) (set [ ("seen", Bson.bool true) ]));
      check "which are alike" (Engine.alike db c "n_1" ~bytes:1000 = ([ [ Bson.Int 1; Int 2; Int 3 ]; [ Int 5; Int 6 ] ], true));
      check "the first of them" (Engine.alike db c "n_1" ~bytes:1 = ([ [ Bson.Int 1; Int 2 ] ], false));
      refused 359 (fun () -> change db c "unique");
      ignore (Engine.remove db c (d [ ("_id", d [ ("$in", l [ i 2; i 3; i 6 ]) ]) ]));
      change db c "unique");
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      check "and it stays so" (List.map (fun (k : Query.Key.spec) -> (k.unique, k.prepare_unique)) (Engine.indexes c) = [ (true, false) ]);
      refused 11000 (fun () -> insert db c 8 3);
      change db c "forceNonUnique";
      insert db c 8 3)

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

let%test_unit "a document comes once, also if some of its keys were cut" =
  let long c = String.make 1390 'm' ^ c in
  let docs = [ doc 1 [ ("b", l [ i 2; s (long "x") ]) ]; doc 2 [ ("b", i 2) ]; doc 3 [ ("b", l [ s (long "x"); s (long "y"); i 5 ]) ] ] in
  with_docs docs (fun db c ->
      index ~sparse:true db c [ ("a", up); ("b", up) ];
      let finds what b expected =
        (* the index does not say all of it *)
        let q = d [ ("b", b); ("c", Null) ] in
        explained db c q "a_1_b_1";
        check_ids what expected (Engine.find db c q);
        check_eq what ~expected:(List.length expected) ~got:(Engine.count db c q)
      in
      finds "a short value beside a long one" (i 2) [ "1"; "2" ];
      finds "one of several long ones" (s (long "y")) [ "3" ]);
  let beside_paths what docs expected =
    with_docs docs (fun db c ->
        index db c [ ("a", up); ("b.$**", up) ];
        let q = d [ ("a", d [ ("$exists", Bool true) ]); ("b.k", d [ ("$gt", i 2) ]); ("c", Null) ] in
        explained db c q "a_1_b.$**_1";
        check_ids what expected (Engine.find db c q);
        check_eq what ~expected:(List.length expected) ~got:(Engine.count db c q))
  in
  let cut_behind = doc 1 [ ("a", i 1); ("b", d [ ("k", i 4); ("m", s (long "x")) ]) ] in
  let cut_before = doc 2 [ ("a", s (long "x")); ("b", d [ ("k", i 4); ("m", i 4) ]) ] in
  beside_paths "a long value at another path" [ cut_behind; doc 3 [ ("a", i 1); ("b", d [ ("k", i 4) ]) ] ] [ "1"; "3" ];
  beside_paths "a long value before the path" [ cut_behind; cut_before ] [ "1"; "2" ]

(* An answer for one key holds for those behind it that begin alike, but not for a key that was cut before the end of what is asked. All that are short
   lie in one page with the first of those that were. *)
let%test_unit "what is known of a short value is not said of a long one" =
  let long k = s (String.make 1500 'm' ^ string_of_int k) in
  let beside few =
    let value k = if k < few then s "k" else if k < few + 5 then s "m" else long k in
    with_docs (List.init 50 (fun k -> doc k [ ("a", i 1); ("b", value k) ])) (fun db c ->
        index db c [ ("a", up); ("b", up) ];
        for k = few + 5 to 49 do
          let q = d [ ("a", d [ ("$gte", i 0) ]); ("b", d [ ("$in", l [ s "k"; long k ]) ]) ] in
          check_eq (Printf.sprintf "%d, and the first %d" k few) ~show:string_of_int ~expected:(few + 1) ~got:(List.length (Engine.find db ~hint:"a_1_b_1" c q))
        done)
  in
  List.iter beside [ 5; 10; 15; 20; 25 ]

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
  damage dir (without_first_entry "entries:1");
  check "an entry less" [ "missing entries: 1" ];
  damage dir (fun table txn -> Store.put txn (table "entries:1") "x" "y");
  check "one that nobody wrote" [ "missing entries: 1"; "entries of no document: 1" ];
  damage dir (fun table txn -> Store.put txn (table "documents:1") "z" (Codec.encode (doc 9 [])); Store.put txn (table "documents:1") "zz" "nonsense");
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
  damage dir (without_first_entry "entries:1");
  damage dir (without_first_entry "entries:2");
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      are_wrong "damaged" [ "a_1"; "b_1" ] db;
      Engine.keep_log db (Some Oplog.usual);
      let last = Engine.oplog_last db in
      Engine.rebuild_indexes db c (fun spec -> spec.name = "b_1");
      are_wrong "but for that one" [ "a_1" ] db;
      Engine.rebuild_indexes db c (fun _ -> true);
      are_wrong "none" [] db;
      check_docs "found by it again" [ doc 1 [ ("a", i 1); ("b", l [ i 1; i 7 ]); ("u", i 1) ] ] (Engine.find db c (d [ ("a", i 1) ]));
      check "a copy has nothing to do for it" (Engine.oplog_last db = last));
  let twin = doc 4 [ ("a", i 4); ("b", i 4); ("u", i 1) ] in
  damage dir (fun table txn -> Store.put txn (table "documents:1") (Query.Key_codec.encode (i 4)) (Codec.encode twin));
  with_db ~dir (fun db ->
      refused 11000 (fun () -> Engine.rebuild_indexes db (Engine.collection db "t") (fun _ -> true));
      are_wrong "all as they were" [ "a_1"; "b_1"; "u_1" ] db)
