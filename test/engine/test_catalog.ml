(* Collections come with their first document, and go. *)
open Support

let%test_unit "asking does not make one" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      check "no documents" (Engine.find db c all = [] && Engine.count db c all = 0 && Engine.distinct db c "a" all = [] && Engine.aggregate db c [] = []);
      check "none removed" (Engine.remove db c all = 0);
      check "none there" (Engine.collection_names db = [] && Engine.collection_opt db "t" = None);
      List.iter (fun name -> refused 73 (fun () -> Engine.collection db name)) [ ""; "a$b"; "a\000b"; String.make 256 'x' ])

let%test_unit "dropped, and used again through the same value" =
  let dir = directory () in
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      index ~unique:true db c [ ("u", up) ];
      Engine.set_validation db c (Validation.make (d [ ("u", d [ ("$exists", Bool true) ]) ]));
      ignore (Engine.insert db c (d [ ("_id", i 1); ("u", i 1) ]));
      Engine.drop_collection db "t";
      check "gone" (Engine.collection_names db = [] && Engine.index_names c = [] && Engine.find db c all = []);
      Engine.drop_collection db "t";
      ignore (Engine.insert db c (d [ ("_id", i 1) ]));
      ignore (Engine.insert db c (d [ ("_id", i 2) ]));
      index db c [ ("u", up) ];
      check_ids "the new index has the new ones" [ "1"; "2" ] (Engine.find db c (d [ ("u", Null) ])));
  with_db ~dir (fun db -> check_ids "also later" [ "1"; "2" ] (Engine.find db (Engine.collection db "t") all))

let%test_unit "names that could be taken for one another" =
  with_db (fun db ->
      let a = Engine.collection db "a" and ab = Engine.collection db "a:b" in
      Engine.ensure_index db a ~name:"b:c" ~keys:(d [ ("x", up) ]) ~unique:false ~sparse:false;
      Engine.ensure_index db ab ~name:"c" ~keys:(d [ ("x", up) ]) ~unique:false ~sparse:false;
      ignore (Engine.insert db a (d [ ("_id", i 1); ("x", i 1) ]));
      check "nothing in the other" (Engine.find db ab (d [ ("x", i 1) ]) = []))

let%test_unit "a file of another version is refused, and stays as it is" =
  let dir = directory () in
  let write f = eio (fun _ -> let store = Store.open_ ~durability:No_sync dir in let txn = Store.begin_write store in f txn (Store.db txn "meta"); ignore (Store.commit txn); Store.close store) in
  write (fun txn meta -> Store.put txn meta "format" "99");
  let refused () = check_raises "other format" (function Catalog.Other_format _ -> true | _ -> false) (fun () -> with_db ~dir ignore) in
  refused ();
  write (fun txn meta -> check "untouched" (Store.get txn meta "format" = Some "99"); Store.clear txn meta; Store.put txn meta "c:users" "x");
  refused ()

let%test_unit "one engine to a directory" =
  eio (fun sw ->
      let dir = directory () in
      let dbs = Databases.at ~sw ~durability:No_sync dir in
      check "none" (Databases.names dbs = [] && Databases.find dbs "main" = None);
      let main = Databases.get dbs "main" in
      check "the same, also through a link" (main == Databases.get (Databases.at ~sw (Filename.concat dir "../" ^ Filename.basename dir)) "main");
      check "listed" (Databases.names dbs = [ "main" ]);
      check_raises "not by itself" (function Invalid_argument _ -> true | _ -> false) (fun () -> Engine.open_ ~sw (Filename.concat dir "main"));
      List.iter (fun name -> check_raises name (( = ) (Databases.Invalid_name name)) (fun () -> Databases.get dbs name)) [ ""; "../x"; "a.b"; String.make 64 'x' ];
      Engine.close main;
      check "opened anew" (Databases.get dbs "main" != main);
      let dbs = Databases.at ~sw dir in
      let one, other = Eio.Fiber.pair (fun () -> Databases.get dbs "new") (fun () -> Databases.get dbs "new") in
      check "one for two who ask at a time, while it waits for the disk" (one == other))

let%test_unit "one that ends, or gets another name, in a transaction" =
  with_db (fun db ->
      let a = Engine.collection db "a" and there () = List.map (fun name -> (name, Engine.count db (Engine.collection db name) all)) (Engine.collection_names db) in
      let show l = String.concat " " (List.map (fun (name, n) -> Printf.sprintf "%s:%d" name n) l) in
      ignore (Engine.insert db a (d [ ("n", i 1) ]));
      index db a [ ("n", up) ];
      let transaction over =
        let tx = Engine.begin_txn db in
        let made = Engine.collection db "made" in
        ignore (Engine.insert_many db ~tx made [ d []; d [] ]);
        Engine.ensure_index db ~tx made ~name:"n_1" ~keys:(d [ ("n", up) ]) ~unique:false ~sparse:false;
        Engine.modify db ~tx made (d [ ("index", d [ ("name", s "n_1"); ("expireAfterSeconds", i 1000) ]) ]);
        Engine.rename_collection db ~tx "made" ~into:"b";
        Engine.drop_collection db ~tx "a";
        over db tx
      in
      transaction Engine.abort_txn;
      check_eq "nothing has happened" ~show ~expected:[ ("a", 1) ] ~got:(there ());
      check_ids "to its index neither" (ids (Engine.find db a all)) (Engine.find db a (d [ ("n", i 1) ]));
      transaction Engine.commit_txn;
      check_eq "all at once" ~show ~expected:[ ("b", 2) ] ~got:(there ());
      let stage = Bson.get (Engine.explain db (Engine.collection db "b") (d [ ("n", i 1) ])) "stage" in
      check "with the index" (stage = Some (s "IXSCAN")))

let%test_unit "a collection under another name" =
  let dir = directory () in
  let heard = ref [] in
  let hear what = fun id _ -> heard := (what ^ id) :: !heard in
  with_db ~dir (fun db ->
      let a = Engine.collection db "a" and b = Engine.collection db "b" in
      ignore (Engine.insert_many db a [ d [ ("_id", i 1); ("n", i 1) ]; d [ ("_id", i 2); ("n", l [ i 2; i 3 ]) ] ]);
      ignore (Engine.insert db b (d [ ("_id", i 9) ]));
      index ~unique:true db a [ ("n", up) ];
      Engine.set_validation db a (Validation.make (d [ ("n", d [ ("$exists", Bson.bool true) ]) ]));
      let observe c what =
        let _stop : unit -> unit =
          Engine.observe db c (Backend.query ()) (Observer.by_fields ~added:(hear (what ^ "+")) ~changed:(fun _ _ _ -> ()) ~removed:(fun id -> hear (what ^ "-") id ()))
        in
        ()
      in
      observe a "a"; observe b "b";
      heard := [];
      refused 48 (fun () -> Engine.rename_collection db "a" ~into:"b");
      refused 26 (fun () -> Engine.rename_collection db "none" ~into:"c");
      Engine.rename_collection db "a" ~replace:true ~into:"b";
      check_eq "observers" ~show:(String.concat " ") ~expected:[ "a-1"; "a-2"; "b+1"; "b+2"; "b-9" ] ~got:(List.sort compare !heard);
      check_ids "gone from there" [] (Engine.find db a all);
      check_eq "and not listed" ~show:(String.concat " ") ~expected:[ "b" ] ~got:(Engine.collection_names db);
      ignore (Engine.insert db a (d [ ("_id", i 1) ]));
      Engine.rename_collection db "a" ~into:"c");
  with_db ~dir (fun db ->
      let b = Engine.collection db "b" in
      check_eq "after opening it again" ~show:(String.concat " ") ~expected:[ "b"; "c" ] ~got:(Engine.collection_names db);
      check_ids "by its index, which knows of arrays" [ "2" ] (Engine.find db b (d [ ("n", i 3) ]));
      check_eq "used" ~show:Bson.to_string ~expected:(s "IXSCAN") ~got:(Option.get (Bson.get (Engine.explain db b (d [ ("n", i 3) ])) "stage"));
      refused 11000 (fun () -> Engine.insert db b (d [ ("n", i 1) ]));
      refused 121 (fun () -> Engine.insert db b all);
      check "sizes" (let z = Engine.sizes db b in z.documents = 2 && z.bytes > 0 && List.map fst z.index_bytes = Engine.index_names b);
      with_db (fun copy ->
          let r = Replica.create copy in
          ignore (Replica.step r ~pull:(fun ~from_lsn -> Engine.oplog_tail db ~from_lsn ~limit:1000));
          check_eq "a replica follows" ~show:(String.concat " ") ~expected:[ "b"; "c" ] ~got:(Engine.collection_names copy);
          check_docs "with all" (Engine.find db b all) (Engine.find copy (Engine.collection copy "b") all)))

let () = exit (run ())
