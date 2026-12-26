(* A process that is forked. The threads that help in a calculation are not there in the child, not even if they were in the middle of it, and the databases
   that its parent has open are closed there. *)
open Hunt_unit
module L = Burrow_lmdb

let d = Bson.doc
let few = 30_000
let key k = Printf.sprintf "%06d" k
let document k = Codec.encode (d [ ("a", Bson.int (k mod 100)); ("b", Bson.int k) ])
let by =
  let sum = d [ ("$sum", Bson.str "$b") ] in
  let _, by, _ = Option.get (Query.Aggregate.grouping (Query.Aggregate.compile [ d [ ("$group", d [ ("_id", Bson.str "$a"); ("sum", sum) ]) ] ])) in
  by

(* of a, a + 100, a + 200 and so on *)
let expected n =
  let each = n / 100 in
  List.init 100 (fun a -> d [ ("_id", Bson.int a); ("sum", Bson.int ((each * a) + (100 * each * (each - 1) / 2))) ])

let with_table ?(n = few) f =
  let dir = Filename.temp_dir "burrow-forks" "" in
  let env = L.env_open dir ~map_size:(1 lsl 30) ~max_dbs:2 ~max_readers:10 ~syncs:false in
  let txn = Option.get (L.write env) in
  let table = Option.get (L.dbi_open txn "t" ~create:true) in
  for k = 0 to n - 1 do L.put txn table (key k) (document k) done;
  ignore (L.commit txn);
  let txn = L.read env in
  Fun.protect (fun () -> f txn table) ~finally:(fun () ->
      L.abort txn;
      L.env_close env;
      Array.iter (fun name -> Sys.remove (Filename.concat dir name)) (Sys.readdir dir);
      Unix.rmdir dir)

(* [then_] is called now and then, once others help *)
let sums ?(then_ = ignore) (txn, table) =
  let pace = ref ignore in
  let t = Calculate.begin_ ~pace:(fun () -> !pace ()) ~matches:(Fun.const true) (Option.get (Query.Calculation.of_grouping by)) in
  pace := (fun () -> if Calculate.was_shared t then then_ ());
  Fun.protect ~finally:(fun () -> Calculate.close t) @@ fun () ->
  let everything : Scan.run = { table; index = false; prefix = 0; ranges = [ ({ lo = ""; hi = None }, false) ]; values = []; inside = []; turns = [] } in
  let all : Scan.part = { backwards = false; runs = [ everything ]; certain = true; key = None } in
  let scan = Scan.open_ txn ~records:table { once = Never; each = 0; nulls = 0; whole = max_int } ~at_once:256 [ all ] in
  Fun.protect ~finally:(fun () -> Scan.close scan) (fun () -> Calculate.follow ~helpers:3 t scan);
  check "others have helped" (Calculate.was_shared t);
  List.of_seq (Seq.concat_map (fun raws -> Seq.map Raw.decode (List.to_seq raws)) (Calculate.documents t))

let are_right what table = check what (sums table = expected few)

(* a child has to have done what it is there for before a minute is over *)
let fork f =
  match Unix.fork () with
  | 0 ->
    ignore (Unix.alarm 60);
    Unix._exit (match f () with () -> 0 | exception e -> prerr_endline (Printexc.to_string e); 1)
  | pid -> pid

let rec ended pid = match Unix.waitpid [] pid with _, how -> how | exception Unix.Unix_error (EINTR, _, _) -> ended pid
let ends_well pid = check "it ends well" (ended pid = WEXITED 0)
let of_its_own () = with_table (fun txn table -> are_right "its own" (txn, table))

let%test_unit "a child finds others that help it" =
  with_table (fun txn table ->
      are_right "before" (txn, table);
      ends_well (fork of_its_own);
      are_right "and after" (txn, table))

let%test_unit "it can be forked while they are at it" =
  if Sys.getenv_opt "ASAN_OPTIONS" <> None then skip "under test/sanitized.sh the child waits for a lock of the checker, which a thread of its parent had";
  with_table (fun txn table ->
      let is_over = Atomic.make false and failed = Atomic.make None in
      let go_on () = while not (Atomic.get is_over) do are_right "of the other thread" (txn, table) done in
      let other = Thread.create (fun () -> try go_on () with e -> Atomic.set failed (Some e)) () in
      Fun.protect (fun () -> List.iter ends_well (List.init 10 (fun _ -> Unix.sleepf 0.003; fork of_its_own))) ~finally:(fun () ->
          Atomic.set is_over true;
          Thread.join other);
      Option.iter raise (Atomic.get failed))

let%test_unit "a calculation does not go on in the child" =
  let n = 200_000 and child = ref 0 in
  with_table ~n (fun txn table ->
      let then_ () = if !child = 0 then match Unix.fork () with 0 -> child := -1; ignore (Unix.alarm 60) | pid -> child := pid in
      match sums ~then_ (txn, table) with
      (* all was read already when it was forked, and is there *)
      | found when !child < 0 -> Unix._exit (if found = expected n then 0 else 1)
      | found -> check "it does in the parent" (found = expected n); check "it was in the middle of it" (!child > 0); ends_well !child
      | exception L.Error _ when !child < 0 -> of_its_own (); Unix._exit 0)

(* ---- a database that is open ------------------------------------------------------------------------------------------ *)

let rec remove path =
  if Sys.is_directory path then begin
    Array.iter (fun name -> remove (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path
  end
  else Sys.remove path

let with_directory f = let dir = Filename.temp_dir "burrow-forks" "" in Fun.protect (fun () -> f dir) ~finally:(fun () -> remove dir)

let is_closed f = match f () with _ -> false | exception Store.Closed -> true
let of_ who = d [ ("by", Bson.str who) ]
let insert ?tx db who k =
  let doc = d [ ("_id", Bson.str (Printf.sprintf "%s %d" who k)); ("by", Bson.str who) ] in
  ignore (Engine.insert db ?tx (Engine.collection db "t") doc)
let count db who = Engine.count db (Engine.collection db "t") (of_ who)
let with_database dir f = Eio_main.run @@ fun _ -> Eio.Switch.run @@ fun sw -> f (Engine.open_ ~sw ~durability:Relaxed dir)

let%test_unit "a child opens the database of its parent anew" =
  with_directory @@ fun dir ->
  let opened = Atomic.make None and is_over = Atomic.make false and written = ref 0 and failed = Atomic.make None in
  let parent db =
    Atomic.set opened (Some db);
    while not (Atomic.get is_over) do
      incr written;
      insert db "parent" !written;
      check "it finds its own" (count db "parent" = !written);
      Eio_unix.sleep 0.0002
    done
  in
  let child n () =
    let db = Option.get (Atomic.get opened) in
    check "it is closed" (Engine.is_closed db && is_closed (fun () -> count db "parent") && is_closed (fun () -> insert db "nobody" n));
    Engine.close db;
    with_database dir (fun db -> for k = 1 to 20 do insert db (Printf.sprintf "child %d" n) k done)
  in
  (* the one that forks is another thread, for a child cannot go on with the loop of its parent *)
  let other = Thread.create (fun () -> try with_database dir parent with e -> Atomic.set failed (Some e)) () in
  let until f = while not (f () || Atomic.get failed <> None) do Unix.sleepf 0.001 done in
  Fun.protect
    (fun () ->
      until (fun () -> !written > 0);
      List.iter ends_well (List.init 4 (fun n -> fork (child n)));
      let before = !written in
      until (fun () -> !written > before + 10))
    ~finally:(fun () -> Atomic.set is_over true; Thread.join other);
  Option.iter raise (Atomic.get failed);
  with_database dir (fun db ->
      check "all of the parent is there" (count db "parent" = !written);
      List.iter (fun n -> check "and all of the children" (count db (Printf.sprintf "child %d" n) = 20)) [ 0; 1; 2; 3 ];
      check "and nothing else" (count db "nobody" = 0))

(* [f] while everybody who wants to open the database in this directory waits, as they do for a process that is just opening it. [f] can end that. *)
let while_nobody_opens dir f =
  let file = Unix.openfile (Filename.concat dir "sync.mdb") [ O_RDWR; O_CREAT ] 0o600 in
  let read (from, _) = check "it hears" (Unix.read from (Bytes.create 1) 0 1 = 1) and tell (_, into) = ignore (Unix.write_substring into "." 0 1) in
  let has_it = Unix.pipe () and is_over = Unix.pipe () in
  let keeps () = Unix.lockf file F_LOCK 1; tell has_it; read is_over in
  let other = fork keeps in
  read has_it;
  f (fun () -> tell is_over; ends_well other);
  List.iter (fun (from, into) -> Unix.close from; Unix.close into) [ has_it; is_over ];
  Unix.close file

let%test_unit "a child opens what its parent was just opening" =
  with_directory @@ fun dir ->
  let shop = Filename.concat dir "shop" in
  Unix.mkdir shop 0o700;
  let begun = Atomic.make false and failed = Atomic.make None in
  let write who =
    Eio_main.run @@ fun _ ->
    Eio.Switch.run @@ fun sw ->
    let all = Databases.at ~sw ~durability:Relaxed dir in
    Atomic.set begun true;
    insert (Databases.get all "shop") who 1
  in
  while_nobody_opens shop (fun let_them ->
      let other = Thread.create (fun () -> try write "parent" with e -> Atomic.set failed (Some e)) () in
      while not (Atomic.get begun) do Unix.sleepf 0.001 done;
      Unix.sleepf 0.05;
      let child = fork (fun () -> write "child") in
      let_them ();
      ends_well child;
      Thread.join other);
  Option.iter raise (Atomic.get failed);
  with_database shop (fun db -> check "both have written" (count db "parent" = 1 && count db "child" = 1))

let%test_unit "a child can read what its parent was just writing into several databases" =
  with_directory @@ fun dir ->
  let with_both f =
    Eio_main.run @@ fun _ ->
    Eio.Switch.run @@ fun sw ->
    let open_ name = Engine.open_ ~sw ~durability:Relaxed (Filename.concat dir name) in
    f (open_ "one") (open_ "two")
  in
  let opened = Atomic.make None and is_over = Atomic.make false and failed = Atomic.make None in
  let parent one two =
    let write session db = ignore (Engine.insert db ~tx:(session db) (Engine.collection db "t") (of_ "parent")) in
    while not (Atomic.get is_over) do
      Engine.in_all [ one; two ] (fun session -> List.iter (write session) [ one; two ]);
      Atomic.set opened (Some (one, two))
    done
  in
  let child () =
    with_both @@ fun one two ->
    let there (db, state) = let draft = Engine.draft ~at:state db in let n = count draft "parent" in Engine.end_draft draft; n in
    check "as much in one as in the other" (match List.map there (snd (Engine.now [ one; two ])) with [ n; m ] -> n = m && n > 0 | _ -> false)
  in
  let other = Thread.create (fun () -> try with_both parent with e -> Atomic.set failed (Some e)) () in
  let rec fork_halfway () =
    match Atomic.get opened with
    | Some (one, two) when count one "parent" > count two "parent" -> fork child
    | _ -> Option.iter raise (Atomic.get failed); Unix.sleepf 0.0001; fork_halfway ()
  in
  Fun.protect (fun () -> List.iter ends_well (List.init 5 (fun _ -> fork_halfway ()))) ~finally:(fun () -> Atomic.set is_over true; Thread.join other);
  Option.iter raise (Atomic.get failed)

(* A commit of several goes from one to the next, and others wait until it is through. The children are forked wherever their parent is in that. *)
let%test_unit "a child writes into several databases, as its parent does" =
  with_directory @@ fun dir ->
  let with_both f =
    Eio_main.run @@ fun _ ->
    Eio.Switch.run @@ fun sw ->
    f (List.map (fun name -> Engine.open_ ~sw ~durability:No_sync (Filename.concat dir name)) [ "one"; "two" ])
  in
  let at_once dbs who n = Engine.in_all dbs (fun session -> List.iter (fun db -> insert ~tx:(session db) db who n) dbs) in
  let by_drafts dbs who n =
    let drafts = List.map (fun (db, at) -> Engine.draft ~at db) (snd (Engine.now dbs)) in
    List.iter (fun draft -> insert draft who n) drafts;
    Engine.commit_drafts drafts ()
  in
  let either dbs who n = if n mod 2 = 0 then at_once dbs who n else by_drafts dbs who n in
  let is_over = Atomic.make false and failed = Atomic.make None and times = Atomic.make 0 and of_parent = Atomic.make ([], []) in
  let parent dbs =
    let drafts = List.map Engine.draft dbs in
    List.iter (fun draft -> insert draft "nobody" 1) drafts;
    Atomic.set of_parent (dbs, drafts);
    while not (Atomic.get is_over) do Atomic.incr times; either dbs "parent" (Atomic.get times) done;
    List.iter Engine.end_draft drafts
  in
  let child n () =
    let dbs, drafts = Atomic.get of_parent and who = Printf.sprintf "child %d" n in
    check "those of its parent are closed" (is_closed (fun () -> at_once dbs who 0) && is_closed (Engine.commit_drafts drafts));
    with_both (fun dbs -> List.iter (either dbs who) [ 1; 2; 3 ])
  in
  let other = Thread.create (fun () -> try with_both parent with e -> Atomic.set failed (Some e)) () in
  let fork_somewhere n = Unix.sleepf (0.0001 *. float_of_int (n mod 7)); ends_well (fork (child n)) in
  while Atomic.get times < 2 && Atomic.get failed = None do Unix.sleepf 0.001 done;
  Fun.protect (fun () -> for n = 1 to 40 do fork_somewhere n done) ~finally:(fun () -> Atomic.set is_over true; Thread.join other);
  Option.iter raise (Atomic.get failed);
  let has db (who, n) = check (Printf.sprintf "all that %s has written is there" who) (count db who = n) in
  let all = ("parent", Atomic.get times) :: List.init 40 (fun n -> (Printf.sprintf "child %d" (n + 1), 3)) in
  with_both (List.iter (fun db -> List.iter (has db) all))

let%test_unit "what its parent is in the middle of goes on" =
  with_directory @@ fun dir ->
  Burrow_system.install ();
  (* pages that nobody reads any more are written to again at once *)
  let store = Store.open_ ~durability:No_sync dir in
  let table = Store.write store (fun txn -> Store.db txn "t") and long c = String.make 3000 c in
  let write c = Store.write store (fun txn -> Store.put txn table "k" (long c)) and get txn = Store.get txn table "k" in
  write 'a';
  let reading = Store.begin_read store and writing = Store.begin_write store in
  Store.put writing table "k" (long 'b');
  let child () =
    List.iter
      (fun (what, f) -> check what (is_closed f))
      [ ("it commits nothing", fun () -> ignore (Store.commit writing)); ("nor together with others", fun () -> ignore (Store.decide [ (store, writing) ]));
        ("it writes nothing", fun () -> ignore (Store.begin_write store)); ("and has nothing to save", fun () -> Store.sync store) ];
    Store.abort writing;
    Store.end_read store reading;
    Store.close store
  in
  let another () =
    let env = L.env_open dir ~map_size:(1 lsl 30) ~max_dbs:10 ~max_readers:10 ~syncs:false in
    check "the parent is the one that writes" (L.write env = None);
    L.env_close env
  in
  List.iter (fun f -> ends_well (fork f)) [ child; another ];
  ignore (Store.commit writing);
  String.iter write "cdefghijklmnopqrstuvwxyz";
  check "it reads on what it has begun with" (get reading = Some (long 'a'));
  Store.end_read store reading;
  check "and finds what is new" (Store.read store get = Some (long 'z'));
  Store.close store

let () = exit (run ())
