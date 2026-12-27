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

let%test_unit "opened again, each collection has its own indexes and its rule, and one that cannot be a rule never was" =
  let dir = directory () in
  let names = [ "a"; "a1"; "ab"; "b" ] and paths = [ "z"; "y"; "x" ] in
  let rule = d [ ("z", d [ ("$gte", i 0) ]) ] in
  let of_all db = List.map (fun name -> List.sort compare (Engine.index_names (Engine.collection db name))) names in
  let before =
    with_db ~dir (fun db ->
        List.iteri (fun n name -> List.iter (fun path -> index db (Engine.collection db name) [ (path, up) ]) (List.filteri (fun k _ -> k <= n) paths)) names;
        let c = Engine.collection db "ab" in
        Engine.set_validation db c (Validation.make rule);
        refused 2 (fun () -> Engine.set_validation db c (Validation.make (d [ ("z", d [ ("$gte_", i 0) ]) ])));
        of_all db)
  in
  with_db ~dir (fun db ->
      check "the indexes" (of_all db = before && List.map List.length before |> List.sort_uniq compare |> List.length = 3);
      let c = Engine.collection db "ab" in
      check "the rule" (Option.bind (Engine.validation c) Validation.rule = Some rule);
      refused 121 (fun () -> Engine.insert db c (d [ ("z", i (-1)) ]));
      ignore (Engine.insert db c (d [ ("z", i 1) ])))

let%test_unit "a file of another version is refused, and stays as it is" =
  let dir = directory () in
  let write f = eio (fun _ -> let store = Store.open_ ~durability:No_sync dir in let txn = Store.begin_write store in f txn (Store.db txn "meta"); ignore (Store.commit txn); Store.close store) in
  write (fun txn meta -> Store.put txn meta "format" "99");
  let refused () = check_raises "other format" (function Catalog.Other_format _ -> true | _ -> false) (fun () -> with_db ~dir ignore) in
  refused ();
  write (fun txn meta -> check "untouched" (Store.get txn meta "format" = Some "99"); Store.clear txn meta; Store.put txn meta "c:users" "x");
  refused ()

let%test_unit "what cannot be opened says which it is, and what to do" =
  let dir = Store.directory (directory ()) in
  let at name = Filename.concat dir name in
  let write name text = Out_channel.with_open_bin name (fun file -> output_string file text) in
  let why f = match eio f with _ -> "" | exception (Engine.Other_format why | Sys_error why | Query.Refused.Refused (38, why)) -> why in
  let is what expected f = check_eq what ~expected ~got:(why f) in
  let open_ name sw = ignore (Engine.open_ ~sw ~durability:No_sync (at name)) and get name sw = ignore (Databases.get (Databases.at ~sw dir) name) in
  write (Filename.concat (Store.directory (at "odd")) "data.mdb") "no database";
  let none = at "odd/data.mdb" ^ " is no database of Burrow" in
  is "somebody else's file" none (open_ "odd");
  is "and by its name" ("the database odd cannot be opened: " ^ none) (get "odd");
  write (at "file") "";
  List.iter
    (fun name ->
      is "a file where a directory should be" (at name ^ ": Not a directory") (open_ name);
      check "and by its name" (contains (why (get "file")) (at "file" ^ ": Not a directory")))
    [ "file"; "file/main" ];
  is "a file with the databases" (at "file" ^ " cannot be read: Not a directory") (fun sw -> ignore (Databases.get (Databases.at ~sw (at "file")) "main"));
  with_db ~dir:(at "old") ignore;
  let store = Store.open_ ~durability:No_sync (at "old") in
  Store.write store (fun txn -> Store.put txn (Store.db txn "meta") "format" "4");
  Store.close store;
  let old = why (open_ "old") in
  check old (String.starts_with ~prefix:(at "old" ^ " has format 4, and this Burrow reads format ") old && contains old "mongodump")

let%test_unit "a program that ends by an exception says no names of modules" =
  List.iter
    (fun e -> let said = Printexc.to_string e in check said (not (contains said "Burrow")))
    [ Engine.Closed; Engine.Other_format "it is old"; Store.Damaged; Store.Full_disk; Store.Disk_failed "EIO"; Databases.Invalid_name "a.b"; Replica.Too_stale;
      Query.Refused.Refused (11000, "it is there"); Codec.Malformed "a length"; Json.Parse_error "at 1" ]

let%test_unit "one engine to a directory" =
  eio (fun sw ->
      let dir = directory () in
      let dbs = Databases.at ~sw ~durability:No_sync dir in
      check "none" (Databases.names dbs = [] && Databases.find dbs "main" = None);
      let main = Databases.get dbs "main" in
      check "the same, also through a link" (main == Databases.get (Databases.at ~sw (Filename.concat dir "../" ^ Filename.basename dir)) "main");
      check "listed" (Databases.names dbs = [ "main" ]);
      check_raises "not by itself" (function Invalid_argument _ -> true | _ -> false) (fun () -> Engine.open_ ~sw (Filename.concat dir "main"));
      List.iter (fun name -> check_raises name (( = ) (Databases.Invalid_name name)) (fun () -> Databases.get dbs name)) [ ""; "../x"; "a.b"; "\xe4"; String.make 64 'x' ];
      refused 13297 (fun () -> Databases.get dbs "Main");
      check "whatever the disk says" (Databases.find (Databases.at ~sw dir) "Main" = None);
      Engine.close main;
      check "opened anew" (Databases.get dbs "main" != main);
      let dbs = Databases.at ~sw dir in
      let one, other = Eio.Fiber.pair (fun () -> Databases.get dbs "new") (fun () -> Databases.get dbs "new") in
      check "one for two who ask at a time, while it waits for the disk" (one == other))

let%test_unit "names that a disk may take for one" =
  eio (fun sw ->
      let dbs = Databases.at ~sw ~durability:No_sync (directory ()) in
      let others (name, other) =
        let engine = Databases.get dbs name in
        check "not there" (Databases.find dbs other = None);
        check "nor is it the other one" (match Databases.get dbs other with made -> made != engine | exception Query.Refused.Refused (13297, _) -> true);
        check "which is there by its own name" (List.mem name (Databases.names dbs))
      in
      List.iter others [ ("straße", "strasse"); ("ä", "a\u{308}"); ("Äb", "äb") ])

let%test_unit "one that cannot be opened says why, and leaves the others alone" =
  eio (fun sw ->
      let dir = directory () in
      Out_channel.with_open_bin (Filename.concat (Store.directory (Filename.concat dir "odd")) "data.mdb") (fun file -> output_string file "no database");
      let dbs = Databases.at ~sw ~durability:No_sync dir in
      let names all = List.map fst all in
      ignore (Databases.get dbs "one");
      List.iter (fun ask -> refused 38 (fun () -> ask dbs "odd")) [ (fun dbs name -> Some (Databases.get dbs name)); Databases.find ];
      check "it is there" (Databases.names dbs = [ "odd"; "one" ]);
      check "but not among those that can be read" (names (Databases.all dbs) = [ "one" ] && names (Databases.opened dbs) = [ "one" ]);
      let anew = Databases.at ~sw ~durability:No_sync dir in
      check "nobody has asked here yet" (Databases.opened anew = []);
      check "all of them are asked for" (names (Databases.all anew) = [ "one" ] && names (Databases.opened anew) = [ "one" ]))

let%test_unit "a database is removed" =
  eio (fun sw ->
      let dir = directory () in
      let dbs = Databases.at ~sw ~durability:No_sync dir in
      let there name = Sys.file_exists (Filename.concat dir name) in
      let db = Databases.get dbs "t" in
      let insert db n = ignore (Engine.insert db (Engine.collection db "c") (d [ ("_id", i n) ])) in
      let count_in db = Engine.count db (Engine.collection db "c") (d []) in
      insert db 1;
      check "not while there is something in it" ((not (Databases.remove dbs "t")) && Databases.get dbs "t" == db);
      Engine.drop_all db;
      check "with its files" (Databases.remove dbs "t" && (not (there "t")) && Databases.names dbs = [] && Databases.find dbs "t" = None);
      check_raises "and what was open is closed" (( = ) Engine.Closed) (fun () -> insert db 2);
      check "it was not there" (Databases.remove dbs "never" && not (there "never"));
      insert (Databases.get dbs "t") 3;
      check "it can be made again" (count_in (Databases.get dbs "t") = 1);
      for round = 1 to 30 do
        Engine.drop_all (Databases.get dbs "t");
        let rec write () = try insert (Databases.get dbs "t") round with Engine.Closed -> write () in
        Eio.Fiber.both write (fun () -> ignore (Databases.remove dbs "t"));
        check "what somebody writes meanwhile is not lost" (count_in (Databases.get dbs "t") = 1)
      done)

(* another process that has the database open until it hears something *)
let hold =
  again "hold" (fun dir _ ->
      eio (fun sw ->
          let db = Engine.open_ ~sw ~durability:No_sync dir in
          print_string "!";
          flush stdout;
          ignore (input_char stdin);
          Engine.close db))

let%test_unit "a database that another process has open is not removed" =
  eio (fun sw ->
      let dir = directory () in
      let dbs = Databases.at ~sw ~durability:No_sync dir in
      Engine.close (Databases.get dbs "t");
      let its_out, out = Unix.pipe ~cloexec:true () and into, its_in = Unix.pipe ~cloexec:true () in
      let pid = hold ~input:into ~output:out (Filename.concat dir "t") "" in
      ignore (Unix.read its_out (Bytes.create 1) 0 1);
      check "it stays" ((not (Databases.remove dbs "t")) && Databases.names dbs = [ "t" ]);
      ignore (Unix.write_substring its_in "!" 0 1);
      ignore (Eio_unix.run_in_systhread (fun () -> Unix.waitpid [] pid));
      check "until the other one has ended" (Databases.remove dbs "t" && Databases.names dbs = []);
      List.iter Unix.close [ its_out; out; into; its_in ])

let%test_unit "one that ends, or gets another name, in a transaction" =
  with_db (fun db ->
      let there () = List.map (fun name -> (name, Engine.count db (Engine.collection db name) all)) (Engine.collection_names db) in
      let show l = String.concat " " (List.map (fun (name, n) -> Printf.sprintf "%s:%d" name n) l) in
      ignore (Engine.insert db (Engine.collection db "a") (d []));
      let transaction over =
        let tx = Engine.begin_txn db in
        let made = Engine.collection db "made" in
        ignore (Engine.insert_many db ~tx made [ d []; d [] ]);
        Engine.ensure_index db ~tx made ~name:"n_1" ~keys:(d [ ("n", up) ]) ~unique:false ~sparse:false;
        Engine.modify db ~tx made (d [ ("index", d [ ("name", s "n_1"); ("expireAfterSeconds", i 1000) ]) ]);
        refused 48 (fun () -> Engine.rename_collection db ~tx "a" ~into:"made");
        Engine.rename_collection db ~tx "made" ~into:"b";
        Engine.drop_collection db ~tx "a";
        over db tx
      in
      transaction Engine.abort_txn;
      check_eq "nothing has happened" ~show ~expected:[ ("a", 1) ] ~got:(there ());
      transaction (fun db tx -> Engine.commit_txn db tx);
      check_eq "all at once" ~show ~expected:[ ("b", 2) ] ~got:(there ());
      check "with the index" (Bson.get (Engine.explain db (Engine.collection db "b") (d [ ("n", i 1) ])) "stage" = Some (s "IXSCAN")))

let%test_unit "a collection under another name" =
  let dir = directory () in
  let heard = ref [] in
  let hear what = fun id _ -> heard := (what ^ id) :: !heard in
  with_db ~log:logged ~dir (fun db ->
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
      with_db ~log:logged (fun copy ->
          let r = Replica.create copy in
          ignore (Replica.step r ~pull:(fun ~after -> Some (tail db ~after)));
          check_eq "a replica follows" ~show:(String.concat " ") ~expected:[ "b"; "c" ] ~got:(Engine.collection_names copy);
          check_docs "with all" (Engine.find db b all) (Engine.find copy (Engine.collection copy "b") all)))

let%test_unit "a transaction is done with what it has dropped" =
  with_db (fun db ->
      let a = Engine.collection db "a" and b = Engine.collection db "b" in
      let fill () = List.iter (fun (c, n) -> ignore (Engine.insert db c (d [ ("_id", i n) ])); index db c [ ("n", up) ]) [ (a, 1); (b, 2) ] in
      let refused_in tx c =
        refused 263 (fun () -> Engine.insert db ~tx c all);
        refused 263 (fun () -> Engine.find db ~tx c all);
        refused 263 (fun () -> Engine.create_indexes db ~tx c [ Query.Key.of_description (d [ ("key", d [ ("x", up) ]) ]) ])
      in
      fill ();
      Engine.together db ~alone:true (fun tx ->
          Engine.drop_collection db ~tx "b";
          refused_in tx b;
          check_ids "the others are as before" [ "1" ] (Engine.find db ~tx a all));
      ignore (Engine.insert db b (d [ ("_id", i 3) ]));
      check_ids "the next one can use the name" [ "3" ] (Engine.find db b all);
      Engine.together db ~alone:true (fun tx ->
          Engine.rename_collection db ~tx ~replace:true "a" ~into:"b";
          refused_in tx b);
      check_ids "all of the new one" [ "1" ] (Engine.find db b all);
      check "and with its index" (Engine.index_names b = [ "n_1" ] && Engine.collection_names db = [ "b" ]))

(* LMDB opens a table for good, and so many at most *)
let%test_unit "collections come and go for ever" =
  eio (fun sw ->
      let dir = directory () in
      let db = Engine.open_ ~sw ~durability:No_sync ~max_dbs:12 dir in
      let there = ref [] in
      let fill name n = ignore (Engine.insert db (Engine.collection db name) (d [ ("_id", i n); ("n", i n) ])); index db (Engine.collection db name) [ ("n", up) ] in
      for n = 1 to 50 do
        let name = Printf.sprintf "c%d" n in
        fill name n;
        there := (name, n) :: !there;
        match !there with
        | [ newest; middle; (oldest, _) ] when n mod 2 = 0 -> Engine.drop_collection db oldest; there := [ newest; middle ]
        | [ (newest, _); middle; (oldest, _) ] -> Engine.rename_collection db newest ~replace:true ~into:oldest; there := [ (oldest, n); middle ]
        | _ -> ()
      done;
      let all_there db =
        check_eq "these" ~show:(String.concat " ") ~expected:(List.sort compare (List.map fst !there)) ~got:(Engine.collection_names db);
        List.iter (fun (name, n) -> check_ids name [ string_of_int n ] (Engine.find db (Engine.collection db name) (d [ ("n", i n) ]))) !there
      in
      all_there db;
      Engine.close db;
      with_db ~dir all_there)

let%test_unit "as many as there is room for" =
  eio (fun sw ->
      let db = Engine.open_ ~sw ~durability:No_sync ~max_dbs:12 (directory ()) in
      let made n = Engine.insert db (Engine.collection db (Printf.sprintf "c%d" n)) (d [ ("_id", i n) ]) in
      let rec fill n = match made n with _ -> fill (n + 1) | exception Query.Refused.Refused (264, _) -> n in
      let most = fill 0 in
      let c = Engine.collection db "c0" in
      check "some" (most > 5 && List.length (Engine.collection_names db) = most);
      refused 264 (fun () -> index db c [ ("n", up) ]);
      ignore (Engine.insert db c (d [ ("_id", i 1) ]));
      check_ids "the others go on" [ "0"; "1" ] (Engine.find db c all);
      Engine.drop_collection db "c1";
      check "one has made room" (fill most = most + 1))

let%test_unit "another name costs nothing" =
  let dir = directory () in
  with_db ~dir (fun db ->
      let c = Engine.collection db "a" in
      ignore (Engine.insert_many db c (List.init 5000 (fun n -> d [ ("_id", i n); ("text", s (String.make 200 'x')) ])));
      index db c [ ("text", up) ];
      let size = (Engine.usage db).used_bytes in
      Engine.rename_collection db "a" ~into:"b";
      check "no copy was made" (Int64.sub (Engine.usage db).used_bytes size < 100_000L);
      check "all of it is there" (Engine.count db (Engine.collection db "b") all = 5000 && Engine.index_names (Engine.collection db "b") = [ "text_1" ]))
