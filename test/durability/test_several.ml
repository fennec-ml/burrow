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
   does care, and as soon as he has it open, it is safe. *)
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
  let dir = begin_record nothing ~number:0 in
  let last = Filename.concat (directory "last") "number" in
  let write () =
    Eio_main.run @@ fun _ ->
    Eio.Switch.run @@ fun sw ->
    let db = Engine.open_ ~sw ~durability:Relaxed dir in
    Engine.keep_log db (Some Oplog.usual);
    let write () = ignore (Engine.insert db (Engine.collection db "t") (doc (key ()))) in
    write ();
    Engine.sync db;
    write ();
    Out_channel.with_open_bin last (fun out -> output_string out (string_of_int (Engine.oplog_last db).lsn));
    Unix.kill (Unix.getpid ()) Sys.sigkill
  in
  check "one is killed" (is_killed (snd (Unix.waitpid [] (fork write))));
  let least = int_of_string (Option.get (Recorder.read_file last)) in
  let left () =
    let elsewhere = directory "elsewhere" in
    Recorder.write_all elsewhere (Recorder.left_of `Worst [] (Recorder.events ()));
    Recorder.run "a new start";
    fst (Whole.check ~logged:true elsewhere)
  in
  check_eq "its last write is not safe" ~show:string_of_int ~expected:(least - 1) ~got:(left ());
  Recorder.run "start 0";
  let open_ () = Eio_main.run @@ fun _ -> Eio.Switch.run @@ fun sw -> Engine.close (Engine.open_ ~sw ~durability:Relaxed dir) in
  check "the next one opens it" (not (is_killed (snd (Unix.waitpid [] (fork open_)))));
  ignore (recorded []);
  check_eq "and then it is" ~show:string_of_int ~expected:least ~got:(left ())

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
