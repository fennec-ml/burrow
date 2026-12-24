(* One commit of several databases: it is there in each of them from one moment on, or in none. What a killed process and a power failure leave of it is in
   test/durability. *)
open Support

let by_id n = d [ ("_id", i n) ]
let refused_with code = function Query.Refused.Refused (c, _) -> c = code | _ -> false
let v_of db c n = Option.bind (Engine.find_one db c (by_id n)) (fun doc -> Bson.get_int doc "v")
let put ?tx db c n v = ignore (Engine.update db ?tx c ~multi:false ~upsert:true (by_id n) (set [ ("v", i v) ]))
let plus ?tx db c n amount = ignore (Engine.update db ?tx c ~multi:false ~upsert:true (by_id n) (d [ ("$inc", d [ ("v", i amount) ]) ]))
let last_of db = List.hd (List.rev (tail db))
let of_ (db, _) = db
let its_t db = (db, Engine.collection db "t")

(* one after the other, each with its collection [t] *)
let with_databases ?(place = fun _ -> directory ()) names f =
  eio (fun sw ->
      let rec go opened = function
        | [] -> f (List.rev opened)
        | name :: rest -> using ~name ~log:logged ~dir:(place name) ~sw (fun db -> go (its_t db :: opened) rest)
      in
      go [] names)

let%test_unit "what is written is there in all of them, at one time" =
  with_databases [ "a"; "b"; "c" ] (fun dbs ->
      let a = of_ (List.hd dbs) and by = d [ ("txnNumber", i 7) ] in
      ignore (Engine.insert a (Engine.collection a "other") (by_id 1));
      let write session =
        List.iter (fun (db, c) -> ignore (Engine.insert db ~tx:(session db) c (by_id 1))) dbs;
        List.map (fun (db, c) -> Engine.count db ~tx:(session db) c all) dbs
      in
      check "it sees what it has written" (Engine.in_all (List.map of_ dbs) ~by write = [ 1; 1; 1 ]);
      let entries = List.map (fun (db, _) -> last_of db) dbs in
      let time = (List.hd entries).time in
      check "in each log, by whom and when" (List.for_all (fun (e : Oplog.entry) -> e.ns = "t" && e.session = Some by && e.time = time) entries);
      check "later than all before" (List.for_all (fun (e : Oplog.entry) -> e.ns = "t" || e.time < time) (tail a));
      Engine.in_all (List.rev_map of_ dbs) ~by (fun session -> List.iteri (fun k (db, c) -> for n = 0 to k do put ~tx:(session db) db c (10 + n) k done) dbs);
      let entries = List.concat_map (fun (db, _) -> let time = (last_of db).time in List.filter (fun (e : Oplog.entry) -> e.time = time) (tail db)) dbs in
      check "one after the other, by the names of the databases" (List.map Oplog.nth entries = List.init 6 Fun.id);
      check "of so many" (List.for_all (fun (e : Oplog.entry) -> Option.map (fun (share : Oplog.share) -> share.all) e.share = Some 6) entries);
      check "to bytes and back" (List.map (fun e -> Oplog.decode (Oplog.encode e)) entries = entries))

let%test_unit "or in none" =
  with_databases [ "a"; "b" ] (fun dbs ->
      let write session n (db, c) = put ~tx:(session db) db c n 1 in
      let nothing what = check what (List.for_all (fun (db, c) -> Engine.count db c all = 0 && tail db = []) dbs) in
      check_raises "it has failed" (( = ) Exit) (fun () -> Engine.in_all (List.map of_ dbs) (fun session -> List.iter (write session 1) dbs; raise Exit));
      nothing "nothing of it";
      Engine.in_all (List.map of_ dbs) ignore;
      nothing "nor of one that writes nothing";
      let (a, in_a), (b, in_b) = (List.nth dbs 0, List.nth dbs 1) in
      Engine.in_all [ a; b; a ] (fun session -> write session 2 (a, in_a));
      check "one of them is enough" (Engine.count a in_a all = 1 && Engine.count b in_b all = 0 && tail b = []);
      Engine.in_all [ b; a ] (fun session -> List.iter (write session 3) dbs);
      check "in the logs they come as they are given" ((last_of b).time < (last_of a).time))

let%test_unit "two that name them in another order do not wait for one another" =
  with_databases [ "a"; "b"; "c" ] (fun dbs ->
      let writer order () =
        let mine = List.map (List.nth dbs) order in
        let one_more session (db, c) = plus ~tx:(session db) db c 1 1; Eio.Fiber.yield () in
        for _ = 1 to 30 do Engine.in_all (List.map of_ mine) (fun session -> List.iter (one_more session) mine) done
      in
      let alone () = let b, in_b = List.nth dbs 1 in for _ = 1 to 30 do Engine.together b (fun tx -> plus ~tx b in_b 1 1); Eio.Fiber.yield () done in
      Eio.Fiber.all [ writer [ 0; 1; 2 ]; writer [ 2; 1; 0 ]; writer [ 1; 0 ]; alone ];
      check "each has done it" (List.map (fun (db, c) -> v_of db c 1) dbs = [ Some 90; Some 120; Some 60 ]))

let%test_unit "drafts of several, and somebody is in the way of one" =
  with_databases [ "a"; "b" ] (fun dbs ->
      let (a, in_a), (b, in_b) = (List.nth dbs 0, List.nth dbs 1) in
      let begun () = List.map (fun (db, _) -> its_t (Engine.draft db)) dbs in
      let write drafts n v = List.iter (fun (draft, c) -> put draft c n v) drafts and in_both n = (v_of a in_a n, v_of b in_b n) in
      let noted = ref [] in
      let note db tx =
        noted := (if db == a then "a" else "b") :: !noted;
        ignore (Engine.insert db ~tx (Engine.collection db "notes") all)
      in
      let notes db = Engine.count db (Engine.collection db "notes") all in
      List.iter (fun (db, c) -> put db c 0 0) dbs;
      let first = begun () and second = begun () in
      write first 1 10;
      put a in_a 2 20;
      Engine.commit_drafts (List.map of_ first) ~note ();
      check "of the first one all is there" (in_both 1 = (Some 10, Some 10) && v_of a in_a 2 = Some 20);
      check "with a note in each" (List.sort compare !noted = [ "a"; "b" ]);
      write second 3 30;
      put b in_b 3 31;
      check_raises "the second one comes too late in one of them" (refused_with 112) (fun () -> Engine.commit_drafts (List.map of_ second) ~note ());
      check "and has nothing in the other" (in_both 3 = (None, Some 31) && notes a = 1 && notes b = 1);
      check "it is over" (List.for_all (fun (db, _) -> Engine.states db = 0) dbs);
      let third = begun () in
      write third 3 32;
      Engine.commit_drafts (List.map of_ third) ~by:(d [ ("txnNumber", i 1) ]) ();
      check "what it had claimed is free for the next one" (in_both 3 = (Some 32, Some 32));
      check "which has one time" ((last_of a).time = (last_of b).time);
      (* who writes into one of those that he has seen changes nothing in the other *)
      let fourth = begun () and before = (last_of b).lsn in
      List.iter (fun (draft, c) -> ignore (Engine.count draft c all)) fourth;
      put (of_ (List.hd fourth)) (snd (List.hd fourth)) 4 40;
      Engine.commit_drafts (List.map of_ fourth) ~note ();
      check "one alone" (in_both 4 = (Some 40, None) && (last_of b).lsn = before && notes a = 2 && notes b = 1))

(* The first one waits until nobody else writes into [a], and the others for him. *)
let at_the_same_time (a, _) commits =
  let tx = Engine.begin_txn a in
  let result commit () = match commit () with () -> `Done | exception e when refused_with 112 e -> `Refused in
  let gone_after yields commit = Eio.Fiber.first (result commit) (fun () -> for _ = 1 to yields do Eio.Fiber.yield () done; `Gone) in
  let one (patience, commit) = match patience with Some yields -> gone_after yields commit | None -> result commit () in
  Eio.Fiber.pair (fun () -> Eio.Fiber.List.map one commits) (fun () -> for _ = 1 to 5 do Eio.Fiber.yield () done; Engine.abort_txn a tx) |> fst

let%test_unit "many clients at a time" =
  with_databases [ "a"; "b"; "c" ] (fun dbs ->
      let a = List.nth dbs 0 and b = List.nth dbs 1 and c = List.nth dbs 2 in
      let commit ?patience ?(is_late = fun _ -> false) ?note n into =
        let drafts = List.map (fun (db, _) -> its_t (Engine.draft db)) into in
        List.iter (fun (draft, c) -> put draft c n n) drafts;
        (* somebody who does not heed what is claimed *)
        List.iter (fun ((db, c) as it) -> if is_late it then put db c n 0) into;
        (patience, fun () -> Engine.commit_drafts (List.map of_ drafts) ~by:(d [ ("txnNumber", i n) ]) ?note ())
      in
      let commits_of (db, _) = let tx = Engine.begin_txn ~snapshot:true db in let n = Engine.moment tx in Engine.abort_txn db tx; n in
      let number doc = if Bson.get doc "v" = Bson.get doc "_id" then Bson.get_int doc "v" else None in
      let there (db, c) = List.filter_map number (Engine.find db c ~sort:(d [ ("_id", up) ]) all) in
      let number (e : Oplog.entry) = Option.map (fun by -> (Option.get (Bson.get_int by "txnNumber"), e)) e.session in
      let numbers (db, _) = List.filter_map number (tail db) in
      (* the collections are there *)
      List.iter (fun (db, c) -> put db c 0 1) dbs;
      let before = commits_of a in
      let some = [ commit 1 [ a; b ]; commit 2 [ b; a ]; commit 3 [ b; c ]; commit 4 [ a; b; c ] ] in
      check "all succeed" (at_the_same_time a some = [ `Done; `Done; `Done; `Done ]);
      check "each in its own" (List.map there dbs = [ [ 1; 2; 4 ]; [ 1; 2; 3; 4 ]; [ 3; 4 ] ]);
      check "the first one by itself, and then the others at once" (commits_of a = before + 2);
      let share (e : Oplog.entry) = Option.map (fun ({ ahead; all } : Oplog.share) -> (ahead, all)) e.share and time (_, (e : Oplog.entry)) = e.time in
      let in_b = numbers b in
      check "in the log each is one by itself, and later than the one before" (List.sort_uniq compare (List.map time in_b) = List.map time in_b);
      check "with its share" (List.map (fun (n, e) -> (n, share e)) in_b = [ (1, Some (1, 2)); (2, Some (1, 2)); (3, Some (0, 2)); (4, Some (1, 3)) ]);
      let is_the_same ((n, _) as it) = match List.assoc_opt n in_b with Some e -> e.time = time it | None -> false in
      check "at one time everywhere" (List.for_all (fun it -> List.for_all is_the_same (numbers it)) dbs);
      let is it other = of_ it == of_ other in
      let some = [ commit 5 [ a; b ]; commit 6 [ b; a ] ~is_late:(is b); commit 7 [ c; b ] ] in
      check "one is refused at once" (at_the_same_time a some = [ `Done; `Refused; `Done ]);
      check "and no other" (List.map there dbs = [ [ 1; 2; 4; 5 ]; [ 1; 2; 3; 4; 5; 7 ]; [ 3; 4; 7 ] ]);
      let some = [ commit 8 [ a; b ]; commit 9 [ a; c ]; commit 10 [ a; b ] ~is_late:(is b); commit 11 [ b; c ] ] in
      check "one is refused after it has written something" (at_the_same_time a some = [ `Done; `Done; `Refused; `Done ]);
      check "and nothing of it is there" (List.map there dbs = [ [ 1; 2; 4; 5; 8; 9 ]; [ 1; 2; 3; 4; 5; 7; 8; 11 ]; [ 3; 4; 7; 9; 11 ] ]);
      let some = [ commit 12 [ a; b ] ~patience:2; commit 13 [ a; b ]; commit 14 [ b; c ] ~patience:1; commit 15 [ c; a ] ] in
      check "some do not wait so long, and one of them was the first" (at_the_same_time a some = [ `Gone; `Done; `Gone; `Done ]);
      check "nothing of them is there" (List.map there dbs = [ [ 1; 2; 4; 5; 8; 9; 13; 15 ]; [ 1; 2; 3; 4; 5; 7; 8; 11; 13 ]; [ 3; 4; 7; 9; 11; 15 ] ]);
      let measured = Engine.collection (of_ a) "measured" in
      Engine.create_collection (of_ a) measured ~kind:(Kind.series "t") ();
      let measures db tx = if db == of_ a then ignore (Engine.insert db ~tx measured (d [ ("t", Bson.Date 1L) ])) in
      let some = [ commit 16 [ a; b ]; commit 17 [ a; b ] ~note:measures; commit 18 [ a; b ] ~is_late:(is a) ] in
      check "one is refused after another one" (at_the_same_time a some = [ `Done; `Done; `Refused ]);
      check "who keeps what it has put off until its end" (Engine.count (of_ a) measured all = 1);
      let give_up = ref ignore in
      let gives_up (patience, commit) =
        let with_ it = give_up := (fun () -> Eio.Cancel.cancel it Exit); commit () in
        (patience, fun () -> try Eio.Cancel.sub with_ with Eio.Cancel.Cancelled _ -> ())
      in
      let gives_up_now _ _ = !give_up (); Eio.Fiber.yield () in
      let some = [ commit 19 [ a; b ]; gives_up (commit 20 [ a; b ]); commit 21 [ a; b ] ~note:gives_up_now ] in
      check "one gives up while it does it for others" (at_the_same_time a some = [ `Done; `Done; `Done ]);
      check "and all is done" (List.for_all (fun n -> List.mem n (there a) && List.mem n (there b)) [ 19; 20; 21 ]);
      check "all is sound" (List.for_all (fun (db, c) -> Check.is_sound (Engine.check db c) && Engine.states db = 0) dbs))

let%test_unit "one moment of all of them" =
  with_databases [ "a"; "b"; "c" ] (fun dbs ->
      let write n = Engine.in_all (List.map of_ dbs) (fun session -> List.iter (fun (db, c) -> put ~tx:(session db) db c 1 n) dbs) in
      write 1;
      let time, states = Engine.now (List.map of_ dbs) in
      write 2;
      let of_it = List.filter (fun (e : Oplog.entry) -> e.id = Bson.Int 1) (tail (of_ (List.hd dbs))) in
      check "until this time all is there" (List.map (fun (e : Oplog.entry) -> e.time <= time) of_it = [ true; false ]);
      let begin_ (db, _) = its_t (Engine.draft ~at:(List.assq db states) db) in
      let drafts = List.map begin_ (List.tl dbs) in
      check "who comes to one of them later sees that moment, too" (List.for_all (fun (draft, c) -> v_of draft c 1 = Some 1) drafts);
      List.iter (fun (draft, _) -> Engine.end_draft draft) drafts;
      Engine.forget (List.assq (of_ (List.hd dbs)) states);
      check "nobody keeps it then" (List.for_all (fun (db, _) -> Engine.states db = 0) dbs);
      Engine.close (of_ (List.nth dbs 1));
      let _, left = Engine.now (List.map of_ dbs) in
      check "one that is closed has none" (List.equal ( == ) (List.map fst left) [ of_ (List.nth dbs 0); of_ (List.nth dbs 2) ]);
      List.iter (fun (_, state) -> Engine.forget state) left)

(* ---- another process ------------------------------------------------------------------------------------------------------- *)

(* It writes a number into both at once, and another one into the first and then into the second. *)
let child dir _ =
  eio (fun sw ->
      let open_ name = its_t (Engine.open_ ~sw ~name ~durability:No_sync (Filename.concat dir name)) in
      let a, in_a = open_ "a" and b, in_b = open_ "b" in
      for n = 1 to 400 do
        Engine.in_all [ a; b ] (fun session -> put ~tx:(session a) a in_a 1 n; put ~tx:(session b) b in_b 1 n);
        put a in_a 2 n;
        put b in_b 2 n
      done;
      Engine.close a;
      Engine.close b)

let spawn = again "together" child

let%test_unit "of what another process writes there is no half" =
  let dir = directory () in
  Unix.mkdir dir 0o700;
  with_databases ~place:(Filename.concat dir) [ "a"; "b" ] (fun dbs ->
      let (a, in_a), (b, in_b) = (List.nth dbs 0, List.nth dbs 1) in
      let pid = spawn dir "" and looks = ref 0 and moments = Hashtbl.create 100 and mine = ref 0 in
      let look () =
        let drafts = List.map (fun (db, at) -> its_t (Engine.draft ~at db)) (snd (Engine.now [ a; b ])) in
        let v n = match List.map (fun (draft, c) -> Option.value ~default:0 (v_of draft c n)) drafts with [ x; y ] -> (x, y) | _ -> fail "both are open" in
        let one, other = v 1 and first, second = v 2 in
        List.iter (fun (draft, _) -> Engine.end_draft draft) drafts;
        incr looks;
        Hashtbl.replace moments (one, first, second) ();
        check_eq "in both" ~show:string_of_int ~expected:one ~got:other;
        check (Printf.sprintf "%d and %d: nothing is there before what was written earlier" first second) (first = second || first = second + 1)
      in
      let one_after_the_other () =
        let seen = snd (Engine.now [ a ]) in
        let v_in (db, at) = let draft, c = its_t (Engine.draft ~at db) in let v = v_of draft c 1 in Engine.end_draft draft; Option.value ~default:0 v in
        let one, later = match List.map v_in (seen @ snd (Engine.now [ b ])) with [ x; y ] -> (x, y) | _ -> fail "both are open" in
        check (Printf.sprintf "%d and then %d: what is there in one is there in the next one that is asked" one later) (one <= later)
      in
      let limit = Unix.gettimeofday () +. patience in
      while v_of b in_b 2 <> Some 400 && Unix.gettimeofday () < limit do
        look ();
        for _ = 1 to 5 do one_after_the_other () done;
        (* and this one does the same beside it *)
        if !looks mod 10 = 0 then begin
          incr mine;
          Engine.in_all [ b; a ] (fun session -> List.iter (fun (db, c) -> put ~tx:(session db) db c 3 !mine) dbs)
        end;
        Eio.Fiber.yield ()
      done;
      check "it ended well" (Eio_unix.run_in_systhread (fun () -> ended pid) = WEXITED 0);
      check (Printf.sprintf "%d looks at %d moments" !looks (Hashtbl.length moments)) (Hashtbl.length moments > 10);
      check "all of it is there" (v_of a in_a 1 = Some 400 && v_of b in_b 3 = Some !mine))

(* so whoever reads can also put in place what somebody has left *)
let%test_unit "nobody opens files to which he may not write" =
  let dir = directory () in
  eio (fun sw -> using ~sw ~dir (fun db -> put db (Engine.collection db "t") 1 1));
  let files = List.map (Filename.concat dir) (Array.to_list (Sys.readdir dir)) in
  let opens () = match eio (fun sw -> using ~sw ~dir (fun db -> v_of db (Engine.collection db "t") 1)) with v -> v = Some 1 | exception Sys_error _ -> false in
  if Unix.getuid () <> 0 then
    List.iter
      (fun file ->
        Unix.chmod file 0o400;
        Fun.protect ~finally:(fun () -> Unix.chmod file 0o600) (fun () -> check (Filename.basename file) (not (opens ()))))
      files;
  check "all of them can be written" (opens ())

(* What is refused has perhaps made a collection before, with an index, and written into some. Nothing of that may be there for those who are written together
   with it, in memory or on the disk. *)
let%test_unit "random ones that make collections, and some are refused" =
  let rounds = match Sys.getenv_opt "BURROW_ROUNDS" with Some n -> int_of_string n | None -> 6 in
  let refused = ref 0 and together = ref 0 in
  for round = 1 to rounds do
    Random.init (round * 7919);
    let dirs = Hashtbl.create 3 and there = ref [] and next = ref 0 in
    let place name = match Hashtbl.find_opt dirs name with Some dir -> dir | None -> let dir = directory () in Hashtbl.add dirs name dir; dir in
    let names = [ "a"; "b"; "c" ] and collections = [ "t"; "u"; "v"; "w" ] in
    let is_there what dbs =
      let one of_db db name =
        let expected = List.sort compare (List.filter_map (fun (its, c, n) -> if its = of_db && c = name then Some n else None) !there) in
        let what = Printf.sprintf "round %d, %s: %s.%s" round what of_db name and show l = String.concat " " (List.map string_of_int l) in
        match Engine.collection_opt db name with
        | None -> check_eq what ~show ~expected ~got:[]
        | Some c ->
          let got = List.map (fun doc -> Option.get (Bson.get_int doc "_id")) (Engine.find db c ~sort:(d [ ("_id", up) ]) all) in
          check_eq what ~show ~expected ~got;
          check (what ^ " is not there for nothing") (expected <> [] || name = "t");
          check_eq (what ^ " has its index") ~show:(String.concat " ") ~expected:[ "v" ] ~got:(Engine.index_names c);
          check (what ^ " is sound") (Check.is_sound (Engine.check db c))
      in
      List.iter2 (fun name (db, _) -> List.iter (one name db) collections) names dbs
    in
    let index db c = Engine.ensure_index db c ~name:"v" ~keys:(d [ ("v", up) ]) ~unique:true ~sparse:false in
    let write db name n v =
      let c = Engine.collection db name in
      let is_new = Engine.collection_opt db name = None in
      ignore (Engine.insert db c (d [ ("_id", i n); ("v", i v) ]));
      if is_new then index db c
    in
    let commit dbs =
      incr next;
      let n = !next and into = List.filter (fun _ -> Random.int 3 > 0) (List.map2 (fun name (db, _) -> (name, db)) names dbs) in
      let into = if Random.bool () then into else List.rev into in
      let some = List.map (fun (name, db) -> (name, Engine.draft db, List.filter (fun _ -> Random.int 3 = 0) collections)) into in
      List.iter (fun (_, draft, its) -> List.iter (fun name -> write draft name n n) its) some;
      (* somebody who does not heed what is claimed *)
      let is_in_the_way (name, db) = if Random.int 12 = 0 then begin write db "t" n (-n); there := (name, "t", n) :: !there end in
      List.iter is_in_the_way into;
      let done_ () = there := List.concat_map (fun (db, _, its) -> List.map (fun c -> (db, c, n)) its) some @ !there in
      (None, fun () -> Engine.commit_drafts (List.map (fun (_, draft, _) -> draft) some) (); done_ ())
    in
    with_databases ~place names (fun dbs ->
        List.iter (fun (db, c) -> index db c) dbs;
        for _ = 1 to 6 do
          let results = at_the_same_time (List.hd dbs) (List.init (2 + Random.int 4) (fun _ -> commit dbs)) in
          refused := !refused + List.length (List.filter (( = ) `Refused) results);
          incr together;
          is_there "in memory" dbs
        done);
    with_databases ~place names (is_there "on the disk")
  done;
  check "some were refused, and not too many" (!refused > !together / 2 && !refused < 3 * !together)

(* ---- money --------------------------------------------------------------------------------------------------------------------- *)

(* Transactions move it between accounts in three databases, some of them at the same time. Whoever looks at all of them finds all of it. *)
let%test_unit "random transactions over three databases" =
  let rounds = match Sys.getenv_opt "BURROW_ROUNDS" with Some n -> int_of_string n | None -> 3 in
  for round = 1 to rounds do
    Random.init (round * 104729);
    with_databases [ "a"; "b"; "c" ] (fun dbs ->
        List.iter (fun (db, c) -> List.iter (fun n -> put db c n 100) [ 1; 2; 3; 4 ]) dbs;
        let sum (db, c) = List.fold_left (fun sum doc -> sum + Option.get (Bson.get_int doc "v")) 0 (Engine.find db c all) in
        let whole what dbs =
          check_eq (Printf.sprintf "round %d: %s" round what) ~show:string_of_int ~expected:1200 ~got:(List.fold_left (fun n it -> n + sum it) 0 dbs)
        in
        let begin_ () = List.map (fun (db, at) -> its_t (Engine.draft ~at db)) (snd (Engine.now (List.map of_ dbs))) in
        let two dbs = let from = Random.int 3 in (List.nth dbs from, List.nth dbs ((from + 1 + Random.int 2) mod 3)) and some () = 1 + Random.int 4 in
        let open_ = ref [] and committed = ref 0 in
        let leave it = open_ := List.filter (( != ) it) !open_; List.iter (fun (draft, _) -> Engine.end_draft draft) it in
        let or_leave it f = match f () with () -> () | exception e when refused_with 112 e -> leave it in
        let move it =
          let (from, a), (into, b) = two it and amount = Random.int 50 in
          or_leave it (fun () -> plus from a (some ()) (-amount); plus into b (some ()) amount)
        in
        let at_once () =
          let (from, a), (into, b) = two dbs and amount = Random.int 50 in
          Engine.in_all [ from; into ] (fun session -> plus ~tx:(session from) from a (some ()) (-amount); plus ~tx:(session into) into b (some ()) amount)
        in
        let end_ it = whole "in a transaction" it; or_leave it (fun () -> Engine.commit_drafts (List.map of_ it) (); incr committed; leave it) in
        for _ = 1 to 200 do
          match (Random.int 10, !open_) with
          | 0, l when List.length l < 5 -> open_ := begin_ () :: l
          | 1, _ -> at_once ()
          | (2 | 3), (_ :: _ as l) -> end_ (List.nth l (Random.int (List.length l)))
          | 4, l when Random.int 4 = 0 -> Eio.Fiber.all (at_once :: List.map (fun it () -> end_ it) l)
          | _, (_ :: _ as l) -> move (List.nth l (Random.int (List.length l)))
          | _, [] -> open_ := [ begin_ () ]
        done;
        List.iter end_ !open_;
        whole "at the end" dbs;
        check "some were committed" (!committed > 5);
        check "sound" (List.for_all (fun (db, c) -> Check.is_sound (Engine.check db c) && Engine.states db = 0) dbs))
  done
