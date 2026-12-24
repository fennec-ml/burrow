(* Power failures, by the thousand. The engine works on its files, and a record is kept of all that it writes and of what it
   tells the disk; see recorder.ml. From that, files are made as a power failure could leave them at any moment, opened, and
   looked at: they have to be as they were after some transaction, whole, and not one from before what was said to be safe. *)
include Hunt_unit

let d = Bson.doc
let i = Bson.int
let all = d []
let pick = Recorder.pick

let rec remove path =
  if Sys.is_directory path then begin
    Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
    Unix.rmdir path
  end
  else Sys.remove path

let home = lazy (let dir = Unix.realpath (Filename.temp_dir "burrow-power" "") in at_exit (fun () -> remove dir); dir)
let made = ref 0
let directory () = incr made; let dir = Filename.concat (Lazy.force home) (string_of_int !made) in Unix.mkdir dir 0o700; dir

type promise =
  | Safe of int (* this change is there *)
  | Written of int (* it is if the system has brought everything to the disk by itself *)

type run = {
  mutable dir : string;
  mutable before : (string * string) list; (* what the disk had when the record began *)
  mutable system : int; (* how many times it was started *)
  states : (int, Bson.t list) Hashtbl.t; (* the documents after each transaction, by the number of its last change *)
  mutable promises : (int * promise) list; (* from which place in the record on; the latest first *)
  mutable begun : int; (* where in the record the session began *)
}

let begin_run () =
  Recorder.forget ();
  Recorder.slow 0;
  let dir = directory () in
  Recorder.watch dir;
  { dir; before = []; system = 1; states = Hashtbl.create 256; promises = []; begun = 0 }

(* The next one has its places on the disk. *)
let end_run run = Recorder.watch ""; Recorder.leftovers := Recorder.read_all run.dir; remove run.dir

let open_ ~sw run level =
  Recorder.run (string_of_int run.system);
  let db = Engine.open_ ~sw ~durability:level run.dir in
  Engine.keep_log db (Some Oplog.usual);
  db

(* ---- a program that writes ---------------------------------------------------------------------------------------------- *)

let text () = match Random.int 15 with 0 -> String.make (2000 + Random.int 9000) 'l' | 1 | 2 -> String.make (Random.int 1500) 'm' | _ -> String.make (Random.int 60) 's'
let doc id = d [ ("_id", i id); ("a", i (Random.int 10)); ("b", Bson.str (string_of_int (Random.int 50))); ("t", Bson.str (text ())) ]
let key () = Random.int 80
let one id = d [ ("_id", i id) ]
let some () = let n = Random.int 10 in d [ ("a", d [ ("$gte", i n); ("$lt", i (n + 2)) ]) ]
let change () = d [ ("$set", d [ ("b", Bson.str (string_of_int (Random.int 50))); ("t", Bson.str (text ())) ]); ("$inc", d [ ("a", i 1) ]) ]

let write_one ?tx db c =
  match Random.int 12 with
  | 0 | 1 | 2 | 3 -> ( try ignore (Engine.insert db ?tx c (doc (key ()))) with Query.Refused.Refused _ -> ())
  | 4 | 5 | 6 -> ignore (Engine.update db ?tx c ~multi:false ~upsert:(Random.bool ()) (one (key ())) (change ()))
  | 7 | 8 -> ignore (Engine.remove db ?tx c (one (key ())))
  | 9 -> ignore (Engine.insert_many db ?tx ~ordered:false c (List.init (Random.int 30) (fun _ -> doc (key ()))))
  | 10 -> ignore (Engine.update db ?tx c ~multi:true ~upsert:false (some ()) (change ()))
  | _ -> ignore (Engine.remove db ?tx c (some ()))

(* There is a time series as well, whose buckets are written as a whole or by what has come to them. *)
let documents db = Engine.collection db "t"
let series db = Engine.collection db "s"
let place () = i (Random.int 3)

let measurement () =
  let more = if Random.int 4 = 0 then [ ("x", Bson.str (text ())) ] else [] in
  d ([ ("at", Bson.Date (Int64.of_int (1000 * Random.int 10_000))); ("place", place ()); ("v", i (Random.int 1000)) ] @ more)

let measure ?tx db c =
  match Random.int 8 with
  | 0 | 1 | 2 | 3 -> ignore (Engine.insert db ?tx c (measurement ()))
  | 4 | 5 -> ignore (Engine.insert_many db ?tx c (List.init (Random.int 30) (fun _ -> measurement ())))
  | 6 -> ignore (Engine.remove db ?tx c (d [ ("v", d [ ("$lt", i (Random.int 400)) ]) ]))
  | _ -> ignore (Engine.update db ?tx c ~multi:true ~upsert:false (d [ ("place", place ()) ]) (d [ ("$set", d [ ("place", place ()) ]) ]))

let write ?tx db = if Random.int 4 = 0 then measure ?tx db (series db) else write_one ?tx db (documents db)

let transaction db =
  let tx = Engine.begin_txn db in
  for _ = 0 to Random.int 6 do write ~tx db done;
  if Random.int 4 = 0 then Engine.abort_txn db tx else Engine.commit_txn db tx

let number db = (Engine.oplog_last db).lsn
let together docs measured = docs @ List.sort Bson.compare measured
let content ?tx db = together (Engine.find db ?tx (documents db) ~sort:(one 1) all) (Engine.find db ?tx (series db) all)
let same = List.equal Bson.same

let indexes db =
  let index ?options of_ name keys () = Engine.ensure_index db (of_ db) ~name ~keys:(d keys) ~unique:false ~sparse:false ?options in
  let some_fields = [ ("wildcardProjection", d [ ("a", i 1); ("b", i 1); ("t", i 1) ]) ] in
  [ (fun () -> Engine.create_collection db (documents db) ()); index documents "a" [ ("a", i 1) ]; index documents "b_a" [ ("b", i (-1)); ("a", i 1) ];
    index documents "columns" [ ("$**", Bson.str "columnstore") ] ~options:some_fields;
    (fun () -> Engine.create_collection db (series db) ~kind:(Kind.series ~meta:"place" "at") ()); index series "v" [ ("v", i 1) ] ]

let promise run p = run.promises <- (Recorder.position (), p) :: run.promises
let promised run place = match List.find_opt (fun (from, _) -> from <= place) run.promises with Some (_, p) -> p | None -> Safe 0

let work run db ~level ~steps =
  let before = number db in
  let note () =
    let n = number db in
    Hashtbl.replace run.states n (content db);
    (* until something is written the last record counts, also if somebody was killed who had written more *)
    match level with Store.Full when n > before -> promise run (Safe n) | No_sync when n > before -> promise run (Written n) | _ -> ()
  in
  (* By asking for it, or as a copy on another machine does, which must never be ahead. It learns nothing from hearing nothing. *)
  let syncing = ref false and copied = ref before in
  let save () = let n = number db in Engine.sync db; promise run (Safe n) in
  let follow () =
    let _, (upto : Oplog.place) = Option.get (Engine.oplog_read db ~after:!copied ~upto:(Engine.oplog_saved db ~least:(Engine.oplog_last db)) 20) in
    if upto.lsn > !copied then begin copied := upto.lsn; promise run (Safe upto.lsn) end
  in
  let sync () = syncing := true; if Random.bool () then save () else follow (); syncing := false in
  note ();
  List.iter (fun make -> make (); note ()) (indexes db);
  let views = ref [] in
  let look (tx, docs) = if not (same docs (content ~tx db)) then fail "a snapshot has changed"; Engine.abort_txn db tx in
  Eio.Switch.run (fun sw ->
      for _ = 1 to steps do
        if Random.int 5 = 0 then transaction db else write db;
        note ();
        if level <> No_sync && (not !syncing) && Random.int 4 = 0 then Eio.Fiber.fork ~sw sync;
        if Random.int 40 = 0 then views := (Engine.begin_txn ~snapshot:true db, content db) :: !views;
        if Random.int 30 = 0 then (List.iter look !views; views := []);
        if Random.int 3 = 0 then Unix.sleepf (Random.float 0.0004);
        Eio.Fiber.yield ()
      done);
  List.iter look !views

(* ---- what is left of it ------------------------------------------------------------------------------------------------- *)

let look_at run ~least dir what =
  let n, found = Whole.check dir in
  let of_ name = Option.value ~default:[] (List.assoc_opt name found) in
  let docs = together (of_ "t") (of_ "s") in
  if n < least then fail (Printf.sprintf "%s: change %d is there, but %d was safe" what n least);
  let expected = match Hashtbl.find_opt run.states n with Some docs -> docs | None when n = 0 -> [] | None -> fail (Printf.sprintf "%s: change %d is not the last of a transaction" what n) in
  if not (same expected docs) then fail (Printf.sprintf "%s: other documents than after change %d" what n);
  n

(* where the files are put that are looked at *)
let elsewhere = lazy (directory ())

(* Opens these files where nothing is recorded, after the system was started so many times; 0 if that cannot be found out. *)
let look_after run ~least ~system files what =
  let dir = Lazy.force elsewhere in
  Recorder.write_all dir files;
  Recorder.run (if system = 0 then "" else string_of_int system);
  look_at run ~least dir what

let fail_at ?(how = `Any) run events place =
  let how, least = match promised run place with Safe n -> (how, n) | Written n -> (`Best, n) in
  let files = Recorder.left_of how run.before (Array.sub events 0 place) in
  let files = if Random.bool () then Recorder.with_memory_of run.dir files else files in
  let what = Printf.sprintf "a power failure at %d of %d" place (Array.length events) in
  (files, Recorder.explained (fun () -> look_after run ~least ~system:(if Random.int 8 = 0 then 0 else run.system + 1) files what))

(* much is different when a session has just begun *)
let some_place run events =
  let n = Array.length events in
  if Random.int 4 = 0 then min n (run.begun + Random.int 100) else Random.int (n + 1)

let failures run ~images =
  let events = Recorder.events () in
  Order.check run.before events;
  for _ = 1 to images do ignore (fail_at run events (some_place run events)) done;
  Array.length events

(* the database goes on with these files, and what is still written to the others does not count *)
let leave run db files =
  let old = run.dir in
  run.dir <- directory ();
  Recorder.write_all run.dir files;
  Recorder.watch run.dir;
  fun () -> Engine.close db; remove old

let end_by_closing run db =
  let n = number db in
  Engine.close db;
  match promised run max_int with Safe _ -> promise run (Safe n) | Written _ -> ()

(* The system still has all that was written. If it can be, the process is just saving something. *)
let end_by_killing run db =
  write db;
  let n = number db in
  Hashtbl.replace run.states n (content db);
  let limit = Unix.gettimeofday () +. Random.float 0.2 in
  Recorder.stop ();
  while (not (Recorder.saving ())) && Unix.gettimeofday () < limit do Recorder.go_on (); Unix.sleepf 0.0001; Recorder.stop () done;
  let files = Recorder.read_all run.dir in
  let let_go = leave run db files in
  Recorder.go_on ();
  let_go ();
  ignore (look_after run ~least:n ~system:run.system files "killed")

(* From one moment on the disk takes nothing any more. When it is well again, the system is the same, and it goes on from what was recorded last. *)
let end_by_failure run db =
  let note () = Hashtbl.replace run.states (number db) (content db) in
  let failed f = match f () with () -> false | exception Store.Disk_failed _ -> true in
  let rec write_on () = if not (failed (fun () -> write db; note (); if Random.int 4 = 0 then Engine.sync db)) then write_on () in
  Recorder.break_after (1 + Random.int 50);
  write_on ();
  (* what was told that it failed can be there, too, and has no number here *)
  let last = number db and docs = content db in
  for n = last + 1 to last + 1000 do Hashtbl.replace run.states n docs done;
  ignore (failed (fun () -> Engine.close db));
  Recorder.broken false;
  let least = match promised run max_int with Safe n | Written n -> n in
  let n = look_after run ~least ~system:run.system (Recorder.read_all run.dir) "the disk has failed" in
  Hashtbl.filter_map_inplace (fun k docs -> if k <= n then Some docs else None) run.states

let end_by_power_failure run db =
  let events = Recorder.events () in
  let files, n = fail_at run events (some_place run events) in
  let let_go = leave run db files in
  Recorder.forget ();
  let_go ();
  run.before <- files;
  run.system <- run.system + 1;
  run.promises <- [ (0, Safe n) ];
  Hashtbl.filter_map_inplace (fun k docs -> if k <= n then Some docs else None) run.states

let session run ~steps ~images =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let level = pick [ Store.Relaxed; Relaxed; Relaxed; Full; Full; No_sync ] in
  (* sometimes each commit packs what is written of the index of columns, and sometimes there are notes for long *)
  Catalog.some_notes := pick [ 0; 5; 40; 1024 ];
  run.begun <- Recorder.position ();
  if level = No_sync then promise run (Written (match promised run max_int with Safe n | Written n -> n));
  let db = open_ ~sw run level in
  work run db ~level ~steps;
  let events = failures run ~images in
  (match Random.int 4 with
   | 0 -> end_by_closing run db
   | 1 -> end_by_killing run db
   | 2 -> end_by_failure run db
   | _ -> end_by_power_failure run db);
  events

let simulate seed ~sessions ~steps ~images =
  Random.init seed;
  let run = begin_run () in
  match List.init sessions (fun _ -> Recorder.slow (pick [ 0; 200; 1000 ]); session run ~steps ~images) with
  | events -> end_run run; List.fold_left ( + ) 0 events
  | exception e -> Printf.eprintf "seed %d\n%!" seed; raise e

let%test_unit "power failures" = List.iter (fun seed -> ignore (simulate seed ~sessions:4 ~steps:40 ~images:25)) (List.init 8 succ)
let%test_unit "after many transactions" = ignore (simulate 9 ~sessions:2 ~steps:500 ~images:50)

(* ---- single cases --------------------------------------------------------------------------------------------------------- *)

let with_db ?(level = Store.Relaxed) run f = Eio_main.run (fun _ -> Eio.Switch.run (fun sw -> let db = open_ ~sw run level in f db))
let insert db n = ignore (Engine.insert db (Engine.collection db "t") (one n))
let is what expected got = check_eq what ~show:string_of_int ~expected ~got

let within_ten_seconds what f =
  let limit = Unix.gettimeofday () +. 10. in
  while not (f ()) do if Unix.gettimeofday () > limit then fail ("it takes too long: " ^ what); Eio_unix.sleep 0.01 done

let%test_unit "what was written is safe soon, and nobody has to ask for it" =
  let run = begin_run () in
  with_db run (fun db ->
      let note n = Hashtbl.replace run.states (number db) (List.init n (fun k -> one (k + 1))) in
      note 0;
      for n = 1 to 50 do insert db n; note n done;
      let last = number db in
      within_ten_seconds "saving" (fun () -> let events = Recorder.events () in snd (fail_at ~how:`Worst run events (Array.length events)) = last);
      Engine.close db);
  end_run run

let%test_unit "a disk that fails is told, and what it had is there again" =
  let run = begin_run () in
  let docs () = with_db run (fun db -> let n = List.length (content db) in Engine.close db; n) in
  with_db run (fun db ->
      insert db 1;
      Engine.sync db;
      Recorder.broken true;
      let n = ref 1 in
      let failed f = match f () with () -> false | exception Store.Disk_failed _ -> true in
      within_ten_seconds "the failure" (fun () -> incr n; failed (fun () -> insert db !n));
      check "who waits for the disk hears of it" (failed (fun () -> Engine.sync db));
      check "and whoever writes" (failed (fun () -> insert db 1000));
      is "all that was written can be read" (!n - 1) (List.length (content db));
      check "it is told at the end, too" (failed (fun () -> Engine.close db)));
  Recorder.broken false;
  is "what was safe is there" 1 (docs ());
  with_db run (fun db -> insert db 2; Engine.close db);
  is "and it goes on from there" 2 (docs ());
  end_run run

let%test_unit "a data file in the place of another" =
  let run = begin_run () in
  let data () = List.assoc "data.mdb" (Recorder.read_all run.dir) in
  let docs () = Option.fold ~none:0 ~some:List.length (List.assoc_opt "t" (snd (Whole.check run.dir))) in
  let write n = with_db run (fun db -> insert db n; Engine.close db) in
  write 1;
  let old = data () in
  write 2;
  let put data = Recorder.write_all run.dir (("data.mdb", data) :: List.remove_assoc "data.mdb" (Recorder.read_all run.dir)) in
  let newer = data () in
  put old;
  is "an older one" 1 (docs ());
  write 3;
  put newer;
  run.system <- 2;
  Recorder.run "2";
  is "a newer one, and the system was started anew" 2 (docs ());
  put "";
  is "an empty one" 0 (docs ());
  end_run run

(* "test_power.exe soak 1 100" is a long run, with these seeds *)
let () =
  match Sys.argv with
  | [| _; "soak"; from; seeds |] ->
    let from = int_of_string from and events = ref 0 in
    for seed = from to from + int_of_string seeds - 1 do
      events := !events + if seed mod 3 = 0 then simulate seed ~sessions:3 ~steps:1000 ~images:100 else simulate seed ~sessions:6 ~steps:150 ~images:60;
      if seed mod 10 = 0 then Printf.printf "%d (%d events)\n%!" seed !events
    done
  | _ -> exit (run ())
