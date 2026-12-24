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
      let limit = Unix.gettimeofday () +. patience in
      while v_of b in_b 2 <> Some 400 && Unix.gettimeofday () < limit do
        look ();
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
          | _, (_ :: _ as l) -> move (List.nth l (Random.int (List.length l)))
          | _, [] -> open_ := [ begin_ () ]
        done;
        List.iter end_ !open_;
        whole "at the end" dbs;
        check "some were committed" (!committed > 5);
        check "sound" (List.for_all (fun (db, c) -> Check.is_sound (Engine.check db c) && Engine.states db = 0) dbs))
  done
