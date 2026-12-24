(* The power fails while several processes have the database open. Some of them were killed before that, at the worst moments:
   each time right after a certain thing was done to one of the files. The others went on, and new ones came. *)
include Hunt_unit
open Children

let d = Bson.doc
let i = Bson.int
let pick = Recorder.pick

module Id = Query.Id

(* ---- a process that writes until it is killed ------------------------------------------------------------------------------ *)

let one id = d [ ("_id", i id) ]
let key () = Random.int 60
let doc id = d [ ("_id", i id); ("a", i (Random.int 10)); ("t", Bson.str (String.make (Random.int (pick [ 40; 40; 1500; 9000 ])) 't')) ]

let measurement () =
  d [ ("at", Bson.Date (Int64.of_int (1000 * Random.int 5000))); ("of", i (Random.int 3)); ("t", Bson.str (String.make (Random.int (pick [ 40; 40; 1500 ])) 't')) ]

let measure ?tx db c =
  match Random.int 4 with
  | 0 | 1 -> ignore (Engine.insert db ?tx c (measurement ()))
  | 2 -> ignore (Engine.insert_many db ?tx c (List.init (Random.int 30) (fun _ -> measurement ())))
  | _ -> ignore (Engine.remove db ?tx c (d [ ("of", i (Random.int 3)); ("at", d [ ("$lt", Bson.Date (Int64.of_int (1000 * Random.int 5000))) ]) ]))

let write_one ?tx db c =
  match Random.int 7 with
  | 0 | 1 -> ( try ignore (Engine.insert db ?tx c (doc (key ()))) with Query.Refused.Refused _ -> ())
  | 2 | 3 -> let id = key () in ignore (Engine.update db ?tx c ~multi:false ~upsert:true (one id) (doc id))
  | 4 -> ignore (Engine.update db ?tx c ~multi:false ~upsert:false (one (key ())) (d [ ("$inc", d [ ("a", i 1) ]) ]))
  | 5 -> ignore (Engine.remove db ?tx c (one (key ())))
  | _ -> ignore (Engine.insert_many db ?tx ~ordered:false c (List.init (Random.int 30) (fun _ -> doc (key ()))))

let write ?tx db (c, series) = if Random.int 4 = 0 then measure ?tx db series else write_one ?tx db c

let transaction db both =
  let tx = Engine.begin_txn db in
  for _ = 0 to Random.int 5 do write ~tx db both done;
  Engine.commit_txn db tx

let writes dir ?(pause = 0.0005) (level : Store.durability) =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let db = Engine.open_ ~sw ~durability:level dir in
  Engine.keep_log db (Some Oplog.usual);
  let c = Engine.collection db "t" and series = Engine.collection db "s" in
  Engine.create_collection db series ~kind:(Kind.series ~meta:"of" "at") ();
  Engine.ensure_index db c ~name:"a" ~keys:(one 1) ~unique:false ~sparse:false;
  Engine.ensure_index db c ~name:"a_t" ~keys:(d [ ("a", i 1); ("t", i (-1)) ]) ~unique:false ~sparse:false;
  let last () = (Engine.oplog_last db).lsn in
  while true do
    if Random.int 5 = 0 then transaction db (c, series) else write db (c, series);
    (match level with
     | Full -> Recorder.safe (last ())
     | Relaxed when Random.int 20 = 0 -> let n = last () in Engine.sync db; Recorder.safe n
     | _ -> ());
    if Random.int 3 = 0 then Unix.sleepf (Random.float pause)
  done

let begin_ dir level = fork (fun () -> writes dir level)

(* ---- several of them ----------------------------------------------------------------------------------------------------------- *)

(* moments between which a process must not think that the others know what it has done *)
let moments = Recorder.[ (Written, Data); (Order_begun, Data); (Order_done, Data); (Written, Sync); (Written, Sync); (Sync_begun, Sync); (Sync_done, Sync) ]

(* The last of them does not want to be safe from anything. As long as one of the others has it open, too, it is all the same. *)
let some_die dir ~times = some_die (begin_ dir) [ Store.Relaxed; Relaxed; Full; No_sync ] ~moments ~times

(* ---- what is left of it -------------------------------------------------------------------------------------------------------- *)

let look dir ~least what =
  let n, _ = Whole.check ~logged:true dir in
  if n < least then fail (Printf.sprintf "%s: change %d is there, but %d was safe" what n least);
  n

let is_safe (e : Recorder.event) = e.what = Safe
let safe events ~before = Array.fold_left (fun n (e : Recorder.event) -> if is_safe e then max n e.at else n) before events

(* [before]: the files, and the change that they have for sure *)
let power_fails ?(from = 0) ?until dir (files, before) events =
  let until = Option.value ~default:(Array.length events) until in
  let place = from + Random.int (until - from + 1) in
  let until = Array.sub events 0 place in
  let left = Recorder.left_of `Any files until in
  let left = if Random.bool () then Recorder.with_memory_of dir left else left in
  let elsewhere = directory "elsewhere" in
  Recorder.write_all elsewhere left;
  Recorder.run "a new start";
  let least = safe until ~before in
  (left, Recorder.explained (fun () -> look elsewhere ~least (Printf.sprintf "a power failure at %d of %d" place (Array.length events))))

let nothing = ([], 0)

let begin_record state ~number =
  let dir = directory (string_of_int number) in
  Recorder.write_all dir (fst state);
  Recorder.forget ();
  Recorder.watch dir;
  Recorder.run (Printf.sprintf "start %d" number);
  dir

(* one more process has it open, and does nothing with it but to want it safe *)
let kept_open dir f =
  let pid = fork (fun () -> ignore (Store.open_ ~durability:Relaxed dir); Recorder.safe 0; Unix.sleep 1000) in
  Fun.protect ~finally:(fun () -> kill pid) (fun () -> wait_for "to open it" (fun () -> Array.exists is_safe (Recorder.events ())); f ())

(* What was done to these files. Whatever the disk had of that at any moment, it was enough. *)
let recorded files =
  Recorder.slow 0;
  Recorder.watch "";
  let events = Recorder.events () in
  Order.check files events;
  events

let session state ~number ~times ~images =
  let dir = begin_record state ~number in
  Recorder.slow (pick [ 0; 1000; 30000 ]);
  kept_open dir (fun () -> some_die dir ~times);
  let events = recorded (fst state) in
  ignore (look dir ~least:(safe events ~before:(snd state)) "all were killed");
  for _ = 1 to images do ignore (power_fails dir state events) done;
  power_fails dir state events

let simulate seed ~sessions ~times ~images =
  Random.init seed;
  match List.fold_left (fun state number -> session state ~number ~times ~images) nothing (List.init sessions succ) with
  | state -> for number = 1 to sessions do remove (directory (string_of_int number)) done; state
  | exception e -> Printf.eprintf "seed %d\n%!" seed; raise e

let%test_unit "some are killed, then the power fails" = List.iter (fun seed -> ignore (simulate seed ~sessions:3 ~times:6 ~images:30)) [ 1; 2 ]

let next events ~after what file =
  Array.find_mapi (fun k (e : Recorder.event) -> if k > after && e.what = what && e.file = file then Some k else None) events

(* where the record begins that follows on the one of the dead process, and where it is on the disk *)
let next_record events ~after =
  let ( let* ) = Option.bind in
  let* dead = next events ~after Written Sync in
  let* from = next events ~after:dead Written Sync in
  let* until = next events ~after:from Sync_done Sync in
  Some (from, until)

(* The disk may have the record of the dead one, or not, when the next state is recorded. Only what is written just then can do harm. *)
let one_leaves_a_record () =
  let dir = begin_record nothing ~number:0 in
  Recorder.slow 50_000;
  let from = ref 0 in
  let another () = next_record (Recorder.events ()) ~after:(!from - 1) in
  kept_open dir (fun () ->
      let pids = List.init 2 (fun _ -> fork (fun () -> writes dir ~pause:0.1 Store.Relaxed)) in
      Fun.protect ~finally:(fun () -> List.iter kill pids) (fun () ->
          Unix.sleepf 0.2;
          from := Recorder.position ();
          Recorder.kill Written Sync;
          wait_for "the moment" Recorder.killed;
          wait_for "another record" (fun () -> Unix.sleepf 0.02; another () <> None)));
  let events = recorded [] in
  let from, until = Option.get (another ()) in
  for _ = 1 to 20 do ignore (power_fails dir ~from ~until nothing events) done

let%test_unit "one was killed before its record was on the disk" =
  Random.init 1;
  for _ = 1 to 8 do one_leaves_a_record () done

(* while a process forgets the records, if there are any *)
let forgetting = Recorder.[ (Sync_done, Data); (Written, Sync); (Order_done, Sync); (Sync_begun, Sync); (Sync_done, Sync) ]

(* Two that do not care have it alone at first, and one of them is killed when it makes the file unsafe. Then somebody comes who
   does care, and as soon as that one has it open, it is safe. *)
let someone_cares state ~images =
  let dir = begin_record state ~number:0 in
  let what, file = pick forgetting in
  Recorder.kill what file;
  let pids = List.init 2 (fun _ -> begin_ dir Store.No_sync) in
  Fun.protect ~finally:(fun () -> List.iter kill pids) (fun () ->
      wait_for "the writes" (fun () -> Recorder.killed () || Recorder.position () > 300);
      if not (Recorder.killed ()) then Recorder.kill Written Data;
      wait_for "the moment" Recorder.killed;
      Unix.sleepf (Random.float 0.02);
      kept_open dir (fun () -> Unix.sleepf (Random.float 0.03)));
  let events = recorded (fst state) in
  let from = Option.get (Array.find_index is_safe events) in
  for _ = 1 to images do ignore (power_fails dir ~from state events) done

let%test_unit "whoever wants it safe saves what others have written who do not" =
  Random.init 1;
  let state = session nothing ~number:1 ~times:0 ~images:0 in
  someone_cares nothing ~images:10;
  for _ = 1 to 12 do someone_cares state ~images:10 done

(* Others may have read since then what the dead one has written, and nobody writes any more. *)
let%test_unit "what a dead one has left is saved by the next one" =
  Random.init 4;
  let last = Filename.concat (directory "last") "number" in
  let write dir () =
    Eio_main.run @@ fun _ ->
    Eio.Switch.run @@ fun sw ->
    let db = Engine.open_ ~sw ~durability:Relaxed dir in
    Engine.keep_log db (Some Oplog.usual);
    let write () = ignore (Engine.insert db (Engine.collection db "t") (doc (key ()))) in
    write ();
    Engine.sync db;
    Out_channel.with_open_bin last (fun out -> output_string out (string_of_int ((Engine.oplog_last db).lsn + 1)));
    write ();
    Unix.kill (Unix.getpid ()) Sys.sigkill
  in
  let left () =
    let elsewhere = directory "elsewhere" in
    Recorder.write_all elsewhere (Recorder.left_of `Worst [] (Recorder.events ()));
    Recorder.run "a new start";
    fst (Whole.check ~logged:true elsewhere)
  in
  (* on a busy machine its last write can be safe before it gets to its end *)
  let rec leaves ~tries =
    let dir = begin_record nothing ~number:0 in
    check "one is killed" (is_killed (snd (Unix.waitpid [] (fork (write dir)))));
    let least = int_of_string (Option.get (Recorder.read_file last)) in
    if left () = least && tries > 1 then leaves ~tries:(tries - 1) else (dir, least)
  in
  let dir, least = leaves ~tries:20 in
  check_eq "its last write is not safe" ~show:string_of_int ~expected:(least - 1) ~got:(left ());
  Recorder.run "start 0";
  let open_ () = Eio_main.run @@ fun _ -> Eio.Switch.run @@ fun sw -> Engine.close (Engine.open_ ~sw ~durability:Relaxed dir) in
  check "the next one opens it" (not (is_killed (snd (Unix.waitpid [] (fork open_)))));
  ignore (recorded []);
  check_eq "and then it is" ~show:string_of_int ~expected:least ~got:(left ())

(* ---- a record that the disk may not have --------------------------------------------------------------------------------------- *)

(* What a power failure leads back to is certain once the disk has said so. Here somebody was killed before that, or it said no, and one more goes on from
   there. Nothing that the disk may still need can be written over then. *)

let insert db = ignore (Engine.insert db (Engine.collection db "t") (d [ ("t", Bson.str (String.make 500 't')) ]))

(* Each document is saved before the next one comes, so the pages of an old state are soon used again. *)
let write_some dir level times =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let db = Engine.open_ ~sw ~durability:level dir in
  Engine.keep_log db (Some Oplog.usual);
  for _ = 1 to times do
    insert db;
    if level <> Store.No_sync then begin Engine.sync db; Recorder.safe (Engine.oplog_last db).lsn end
  done;
  Engine.close db

let ended f = snd (Unix.waitpid [] (fork f))
let one_writes dir level = check "one has written" (not (is_killed (ended (fun () -> write_some dir level 3))))

(* It is looked at from where on something is safe. *)
let goes_on dir level =
  let begun = Recorder.position () in
  one_writes dir level;
  let events = recorded [] in
  let from = Array.find_mapi (fun k e -> if k > begun && is_safe e then Some k else None) events in
  Option.iter (fun from -> ignore (power_fails ~from dir nothing events)) from

let each l f = List.iter f l

(* [f 1], [f 2], ..., as long as something has happened at this step *)
let at_each_step f = let rec go step = if f step then go (step + 1) in go 1

let%test_unit "one is killed, whatever it does just then, and another one goes on" =
  Random.init 1;
  each [ "it has a name"; "" (* not every system says when it was started *) ] @@ fun start ->
  each [ Store.Relaxed; No_sync ] @@ fun level ->
  each [ Store.Relaxed; No_sync ] @@ fun next ->
  at_each_step @@ fun step ->
  let dir = begin_record nothing ~number:0 in
  Recorder.run start;
  one_writes dir Relaxed;
  Recorder.kill_after step;
  let has_died = is_killed (ended (fun () -> write_some dir level 1)) in
  Recorder.kill_after 0;
  goes_on dir next;
  has_died

let failed f = match f () with () -> false | exception Store.Disk_failed _ -> true
let failures () = Array.fold_left (fun n (e : Recorder.event) -> if e.what = Failed then n + 1 else n) 0 (Recorder.events ())

(* Whether it has failed at this step, or later. *)
let one_fails dir level step =
  let before = failures () in
  let has_failed () = failures () > before in
  let session () =
    Eio_main.run @@ fun _ ->
    Eio.Switch.run @@ fun sw ->
    match Engine.open_ ~sw ~durability:level dir with
    | exception Sys_error _ -> () (* it was to save what others have left, or to go back *)
    | db ->
      let is_told = failed (fun () -> insert db; Engine.sync db) in
      check "who waits for the disk hears of it" (is_told = has_failed ());
      Recorder.break_after 0;
      Recorder.broken false;
      check "nothing is written any more, even if the disk is well again" (failed (fun () -> insert db) = is_told);
      check "it is told at the end, too" (failed (fun () -> Engine.close db) = is_told || level = No_sync)
  in
  Recorder.break_after step;
  check "it has ended by itself" (not (is_killed (ended session)));
  Recorder.break_after 0;
  has_failed ()

(* If there is no record yet, there is nothing to go back to, and the disk may not have any of what the file has. *)
let%test_unit "the disk fails, and it goes back to what that has" =
  Random.init 1;
  each [ Store.Relaxed; No_sync ] @@ fun before ->
  each [ Store.Relaxed; Full; No_sync ] @@ fun level ->
  at_each_step @@ fun step ->
  let dir = begin_record nothing ~number:0 in
  one_writes dir before;
  let had = 4 (* changes *) and has_failed = one_fails dir level step in
  let now = look dir ~least:had "opened anew" in
  check "what was there is, and perhaps what came last" (now <= had + 1 || not has_failed);
  goes_on dir Relaxed;
  has_failed

let%test_unit "the disk fails once more while it goes back" =
  each [ Store.Relaxed; No_sync ] @@ fun next ->
  at_each_step @@ fun step ->
  let dir = begin_record nothing ~number:0 in
  one_writes dir Relaxed;
  check "it has failed" (one_fails dir Relaxed 1);
  let once_more = one_fails dir Relaxed step in
  goes_on dir next;
  once_more

(* One that has begun before the disk failed can still commit, and then the disk may say that it has everything. But it has lost what it was to save before. *)
let commit_late dir step =
  Eio_main.run @@ fun _ ->
  let begin_ store key = let txn = Store.begin_write store in Store.put txn (Store.db txn "t") key ""; txn in
  let write store key = ignore (Store.commit (begin_ store key)) in
  let store = Store.open_ ~durability:Relaxed dir in
  write store "a";
  Store.sync store;
  Recorder.break_after step;
  match write store "b"; begin_ store "c" with
  | exception Store.Disk_failed _ -> () (* it was not early enough *)
  | late ->
    let has_failed = failed (fun () -> Store.sync store) in
    Recorder.break_after 0;
    Recorder.broken false;
    ignore (Store.commit late);
    Unix.sleepf 0.15 (* in a tenth of a second it would be saved *);
    check "it is told at the end, too" (failed (fun () -> Store.close store) = has_failed);
    let store = Store.open_ dir in
    let there = Store.read store (fun txn -> List.of_seq (Seq.map fst (Store.entries_of txn (Option.get (Store.existing txn "t")) Store.everything))) in
    Store.close store;
    check "what was safe is there" (List.mem "a" there);
    check "what came after the failure is not" (List.mem "c" there <> has_failed)

let%test_unit "what is committed after the disk has failed is not saved" =
  at_each_step @@ fun step ->
  let dir = begin_record nothing ~number:0 in
  check "it has ended by itself" (not (is_killed (ended (fun () -> commit_late dir step))));
  Recorder.break_after 0;
  ignore (recorded []);
  failures () > 0

(* ---- ids ------------------------------------------------------------------------------------------------------------------------- *)

let said_by f =
  let from, into = Unix.pipe () in
  let pid = fork (fun () -> let out = Unix.out_channel_of_descr into in Marshal.to_channel out (f ()) []; flush out; Unix._exit 0) in
  Unix.close into;
  let said = In_channel.input_all (Unix.in_channel_of_descr from) in
  check "it ended by itself" (snd (Unix.waitpid [] pid) = WEXITED 0);
  Marshal.from_string said 0

let%test_unit "each that was forked makes ids of its own" =
  Burrow_system.install ();
  let some () = List.concat (List.init 3 (fun _ -> [ Id.random_id (); Id.object_id () ])) in
  let mine = some () in
  let ids = mine @ List.concat (List.init 4 (fun _ -> said_by some)) in
  check_eq "different ones" ~show:string_of_int ~expected:(List.length ids) ~got:(List.length (List.sort_uniq String.compare ids))

let%test_unit "a bucket whose id is taken gets another one" =
  let dir = begin_record nothing ~number:0 and forks = !Id.forks in
  (* Those who are forked once take these for their own, and so all of them make the same. *)
  Id.forks := Fun.const 1;
  ignore (Id.object_id ());
  let measure place () =
    Eio_main.run @@ fun _ ->
    Eio.Switch.run @@ fun sw ->
    let db = Engine.open_ ~sw dir in
    let c = Engine.collection db "s" in
    Engine.create_collection db c ~kind:(Kind.series ~meta:"of" "at") ();
    for n = 1 to 5 do ignore (Engine.insert db c (d [ ("at", Bson.Date 0L); ("of", i ((10 * place) + n)) ])) done;
    Engine.close db
  in
  List.iter (fun place -> said_by (measure place)) [ 1; 2; 3 ];
  Id.forks := forks;
  Recorder.watch "";
  let _, found = Whole.check dir in
  check_eq "all are there" ~show:string_of_int ~expected:15 ~got:(List.length (List.assoc "s" found))

(* "test_several.exe soak 1 100" is a long run, with these seeds *)
let () =
  match Sys.argv with
  | [| _; "soak"; from; seeds |] ->
    let from = int_of_string from in
    for seed = from to from + int_of_string seeds - 1 do
      let state = simulate seed ~sessions:4 ~times:10 ~images:80 in
      for _ = 1 to 20 do someone_cares state ~images:20 done;
      Printf.printf "%d %!" seed
    done;
    print_newline ()
  | _ -> exit (run ())
