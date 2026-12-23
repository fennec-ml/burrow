(* What single writes do and refuse, and what is left when they fail. *)
open Support

let doc n more = d (("_id", i n) :: more)

let%test_unit "ids" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      (match Engine.insert db c (d [ ("n", i 1) ]) with
       | Object_id o -> check "made here" (String.length o = 24)
       | v -> fail (Bson.to_string v));
      let odd : Bson.t list = [ Int 7; d [ ("a", i 1); ("b", i 2) ]; Date 5L; String (String.make 3000 'x'); String (String.make 3000 'x' ^ "y"); Null ] in
      List.iter (fun id -> check "as given" (Bson.same id (Engine.insert db c (d [ ("_id", id) ])))) odd;
      List.iter
        (fun id ->
          refused 11000 (fun () -> Engine.insert db c (d [ ("_id", id); ("again", i 1) ]));
          check_docs "found by it" [ d [ ("_id", id) ] ] (Engine.find db c (d [ ("_id", d [ ("$eq", id) ]) ])))
        odd;
      refused 11000 (fun () -> Engine.insert db c (d [ ("_id", Float 7.) ]));
      check_raises "no arrays" (function Refused.Refused _ -> true | _ -> false) (fun () -> Engine.insert db c (d [ ("_id", l []) ]));
      check_eq "nothing else went in" ~show:string_of_int ~expected:7 ~got:(Engine.count db c all))

let%test_unit "several at once, until one is refused or past it" =
  with_docs [ doc 2 [] ] (fun db c ->
      let docs = [ doc 1 []; doc 2 []; doc 3 [] ] in
      let ok l = List.map Result.is_ok l in
      check "ordered" (ok (Engine.insert_many db c docs) = [ true; false ]);
      check "not ordered" (ok (Engine.insert_many db c ~ordered:false (doc 4 [] :: docs)) = [ true; false; false; true ]);
      check_ids "in the end" [ "1"; "2"; "3"; "4" ] (Engine.find db c all))

let%test_unit "an update changes all it matches or none" =
  with_docs (List.init 5 (fun n -> doc n [ ("n", i n) ])) (fun db c ->
      index ~unique:true db c [ ("n", up) ];
      let before = Engine.find db c all in
      refused 11000 (fun () -> Engine.update db c ~multi:true ~upsert:false all (set [ ("n", i 9) ]));
      check_docs "as before" before (Engine.find db c all);
      check_ids "and in the index" [ "3" ] (Engine.find db c (d [ ("n", i 3) ])))

(* more than are in memory at the same time *)
let%test_unit "each of many is changed once, and removed once" =
  let many = 1500 in
  let made = List.init many (fun n -> doc n [ ("n", i n); ("tags", l [ i n; i (n + 1) ]) ]) in
  with_docs made (fun db c ->
      index db c [ ("n", up) ];
      index db c [ ("tags", up) ];
      let from_zero name = d [ (name, d [ ("$gte", i 0) ]) ] and add what = d [ ("$inc", d [ ("n", i 1000); ("m", i 1) ]); ("$push", d [ ("tags", s what) ]) ] in
      let changed what times ?hint selector =
        let r = Engine.update db c ?hint ~multi:true ~upsert:true selector (add what) in
        check (what ^ ": so many") (r = { matched = many; modified = many; upserted = None });
        check_eq (what ^ ": once each") ~expected:many ~got:(Engine.count db c (d [ ("m", i times) ]));
        check_eq (what ^ ": also in the index") ~expected:many ~got:(Engine.count db c (d [ ("n", d [ ("$gte", i (1000 * times)) ]) ]))
      in
      changed "as they lie" 1 all;
      (* each goes ahead of those that are still to come *)
      changed "by an index" 2 ~hint:"n_1" (from_zero "n");
      changed "by one with several entries" 3 ~hint:"tags_1" (from_zero "tags");
      check_eq "a few" ~expected:700 ~got:(Engine.remove db c (d [ ("_id", d [ ("$gte", i 800) ]) ]));
      check_eq "by an index" ~expected:500 ~got:(Engine.remove db c (d [ ("n", d [ ("$gte", i 3300) ]) ]));
      check_eq "all the others" ~expected:300 ~got:(Engine.remove db c all);
      check "nothing is left" (Engine.find db c all = [] && Engine.find db c (from_zero "n") = []))

let%test_unit "counts of what matched and what changed" =
  with_docs (List.init 4 (fun n -> doc n [ ("n", i (min n 2)) ])) (fun db c ->
      let r = Engine.update db c ~multi:true ~upsert:false all (set [ ("n", i 2) ]) in
      check "4 matched, 2 changed" (r = { matched = 4; modified = 2; upserted = None });
      let r = Engine.update db c ~multi:false ~upsert:true (d [ ("_id", i 9); ("k", s "v") ]) (d [ ("$inc", d [ ("n", i 1) ]) ]) in
      check "upserted" (r = { matched = 0; modified = 0; upserted = Some (Int 9) });
      check_docs "with the selector's fields" [ doc 9 [ ("k", s "v"); ("n", i 1) ] ] (Engine.find db c (d [ ("_id", i 9) ]));
      check "one of four" (Engine.remove db c ~multi:false (d [ ("n", i 2) ]) = 1);
      check "the rest" (Engine.remove db c all = 4))

let%test_unit "find and modify" =
  with_docs (List.init 3 (fun n -> doc n [ ("n", i n) ])) (fun db c ->
      let sort = d [ ("n", down) ] in
      let was, is, _ = Engine.find_and_modify db c ~sort all (`Update (set [ ("n", i (-1)) ])) in
      check "before" (was = Some (doc 2 [ ("n", i 2) ]) && is = Some (doc 2 [ ("n", i (-1)) ]));
      let was, is, _ = Engine.find_and_modify db c ~sort all `Remove in
      check "removed" (was = Some (doc 1 [ ("n", i 1) ]) && is = None);
      let was, is, r = Engine.find_and_modify db c ~upsert:true (d [ ("_id", i 7) ]) (`Update (set [ ("n", i 7) ])) in
      check "upserted" (was = None && is = Some (doc 7 [ ("n", i 7) ]) && r.upserted = Some (Int 7));
      let was, is, r = Engine.find_and_modify db c (d [ ("_id", i 8) ]) `Remove in
      check "nothing" (was = None && is = None && r.matched = 0))

let%test_unit "a queue for many fibers: each takes a job of its own" =
  with_docs (List.init 200 (fun n -> doc n [ ("done", Bool false) ])) (fun db c ->
      let taken = ref [] in
      let worker () =
        let rec go () =
          match Engine.find_and_modify db c (d [ ("done", Bool false) ]) (`Update (set [ ("done", Bool true) ])) with
          | Some job, _, _ -> taken := job :: !taken; go ()
          | None, _, _ -> ()
        in
        go ()
      in
      Eio.Fiber.all (List.init 8 (fun _ -> worker));
      check_eq "all of them, once" ~show:string_of_int ~expected:200 ~got:(List.length (List.sort_uniq compare !taken));
      check_eq "none twice" ~show:string_of_int ~expected:200 ~got:(List.length !taken))

let%test_unit "a validation" =
  with_docs [ doc 1 []; doc 2 [ ("age", i 3) ] ] (fun db c ->
      let rule = d [ ("age", d [ ("$gte", i 1) ]) ] in
      let change ?tx id fields = ignore (Engine.update db ?tx c ~multi:false ~upsert:false (d [ ("_id", i id) ]) (set fields)) in
      Engine.set_validation db c (Validation.make rule);
      refused 121 (fun () -> Engine.insert db c (doc 3 []));
      refused 121 (fun () -> change 2 [ ("age", i 0) ]);
      refused 121 (fun () -> change 1 [ ("x", i 0) ]);
      Engine.set_validation db c (Validation.make ~level:Moderate rule);
      refused 121 (fun () -> Engine.insert db c (doc 3 []));
      refused 121 (fun () -> change 2 [ ("age", i 0) ]);
      change 1 [ ("x", i 0) ];
      Engine.together db (fun tx ->
          Engine.unchecked tx (fun tx -> change ~tx 2 [ ("age", i 0) ]);
          refused 121 (fun () -> Engine.insert db ~tx c (doc 3 []));
          check "what was not taken" (Option.bind (Engine.invalid tx) (fun doc -> Bson.get doc "_id") = Some (i 3)));
      Engine.set_validation db c (Validation.of_options (d [ ("validator", rule); ("validationAction", s "warn") ]));
      ignore (Engine.insert db c (doc 3 []));
      Engine.set_validation db c None;
      ignore (Engine.insert db c (doc 4 [])))

let%test_unit "what is too large is refused" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      refused 10334 (fun () -> Engine.insert db c (d [ ("x", s (String.make (17 * 1024 * 1024) 'x')) ]));
      check "nor is there a collection" (Engine.collection_names db = []);
      let big = String.make (4 * 1024 * 1024) 'x' in
      let id = Engine.insert db c (d [ ("x", s big) ]) in
      check "4 MB" (Bson.get_string (Option.get (Engine.find_one db c (d [ ("_id", id) ]))) "x" = Some big))

let%test_unit "a query has a limit, if wanted" =
  with_db ~query_limit:5 (fun db ->
      let c = Engine.collection db "t" in
      for n = 1 to 10 do ignore (Engine.insert db c (doc n [ ("n", i n) ])) done;
      refused 292 (fun () -> Engine.find db c all);
      refused 292 (fun () -> Engine.find db c ~sort:(d [ ("n", up) ]) all);
      refused 292 (fun () -> Engine.aggregate db c [ d [ ("$match", all) ] ]);
      check_ids "a few" [ "10"; "9"; "8" ] (Engine.find db c ~sort:(d [ ("n", down) ]) ~limit:3 all);
      check "counting holds nothing" (Engine.count db c all = 10))

let%test_unit "a full disk refuses one write, not those beside it" =
  eio (fun sw ->
      let db = Engine.open_ ~sw ~durability:No_sync ~map_size:(8 lsl 20) (directory ()) in
      let c = Engine.collection db "t" in
      ignore (Engine.insert db c (doc 0 []));
      let big = doc 1 [ ("x", s (String.make (12 lsl 20) 'x')) ] in
      let write x () = match Engine.insert db c x with _ -> "in" | exception Store.Full_disk -> "full" in
      let results = Eio.Fiber.List.map (fun x -> write x ()) [ doc 2 []; big; doc 3 []; doc 4 [] ] in
      check_eq "each its own" ~show:(String.concat " ") ~expected:[ "in"; "full"; "in"; "in" ] ~got:results;
      check_ids "and there they are" [ "0"; "2"; "3"; "4" ] (Engine.find db c all))

let%test_unit "one that fails halfway leaves those beside it alone" =
  with_docs ~log:logged (List.init 5 (fun n -> doc n [ ("n", i n) ])) (fun db c ->
      index ~unique:true db c [ ("n", up) ];
      let insert n () = ignore (Engine.insert db c (doc n [ ("n", i n) ])) in
      let halfway () = refused 11000 (fun () -> Engine.update db c ~multi:true ~upsert:false (d [ ("n", d [ ("$lt", i 5) ]) ]) (set [ ("n", i 50) ])) in
      let taken () = refused 11000 (fun () -> Engine.insert db c (doc 3 [])) in
      Eio.Fiber.all [ insert 10; insert 11; taken; halfway; insert 12; taken; insert 13 ];
      check_ids "all the others, and the old values" [ "0"; "1"; "2"; "3"; "4"; "10"; "11"; "12"; "13" ] (Engine.find db c ~sort:(d [ ("n", up) ]) all);
      check_eq "one entry in the log for each, behind that of the index" ~show:string_of_int ~expected:11 ~got:(List.length (tail db)))

let%test_unit "after the end" =
  eio (fun sw ->
      let db = Engine.open_ ~sw ~durability:No_sync (directory ()) in
      let c = Engine.collection db "t" in
      Engine.close db;
      Engine.close db;
      let closed f = check_raises "closed" (( = ) Engine.Closed) f in
      closed (fun () -> ignore (Engine.insert db c all));
      closed (fun () -> ignore (Engine.find db c all)))

let () = exit (run ())
