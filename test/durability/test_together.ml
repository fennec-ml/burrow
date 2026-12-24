(* One commit of several databases, cut short at every step that it takes: its process is killed there, or the power fails. It has to be there in all of
   its databases or in none of them, and in all as soon as it is on the disk in one of them. *)
include Hunt_unit

let d = Bson.doc
let i = Bson.int
let pick = Recorder.pick
let shuffled l = List.map snd (List.sort compare (List.map (fun x -> (Random.bits (), x)) l))
let some_of l = List.filteri (fun k _ -> k <= Random.int (List.length l)) (shuffled l)

(* A few of all the steps each time, and with BURROW_ROUNDS=1 every one of them, which takes many minutes. *)
let is_thorough = Sys.getenv_opt "BURROW_ROUNDS" <> None
let after step ~some = step + 1 + if is_thorough then 0 else Random.int some
let or_all all some = if is_thorough then all else some

(* ---- what is written ------------------------------------------------------------------------------------------------------- *)

let text () = Bson.str (String.make (Random.int (pick [ 40; 40; 1500; 40_000 ])) 't')
let key () = d [ ("_id", i (Random.int 20)) ]

(* This one does not wait for the disk, and may be lost. *)
let write_alone db =
  let c = Engine.collection db "others" in
  if Random.int 4 = 0 then ignore (Engine.remove db c (key ()))
  else ignore (Engine.update db c ~multi:false ~upsert:true (key ()) (d [ ("$set", d [ ("t", text ()) ]); ("$inc", d [ ("n", i 1) ]) ]))

(* Each commit leaves a document in every one of its databases, which names them all. *)
let write n names ?tx db =
  let c = Engine.collection db "commits" in
  ignore (Engine.insert db ?tx c (d [ ("_id", i n); ("in", Bson.Array (List.map Bson.str names)); ("t", text ()) ]))

let at_once n dbs = Engine.in_all (List.map snd dbs) (fun session -> List.iter (fun (_, db) -> write n (List.map fst dbs) ~tx:(session db) db) dbs)

let with_drafts dbs f =
  let _, states = Engine.now (List.map snd dbs) in
  let drafts = List.map (fun (name, db) -> (name, Engine.draft ~at:(List.assq db states) db)) dbs in
  Fun.protect ~finally:(fun () -> List.iter (fun (_, draft) -> Engine.end_draft draft) drafts) (fun () -> f drafts)

let by_drafts n dbs =
  with_drafts dbs (fun drafts ->
      List.iter (fun (_, draft) -> write n (List.map fst dbs) draft) drafts;
      Engine.commit_drafts (List.map snd drafts) ())

let commit n dbs = if Random.bool () then at_once n dbs else by_drafts n dbs

(* Who has it on the disk has all that came before, and the others go by the decision. *)
let safe_commit ?(waits = fun () -> true) ?(how = commit) n dbs =
  let is_there = how n dbs; List.exists (fun (_, db) -> Engine.durability db = Full) dbs in
  if is_there || waits () then begin if not is_there then Engine.sync (snd (pick dbs)); Recorder.safe n end

let with_all dir levels f =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let open_ (name, level) = (name, Engine.open_ ~sw ~name ~durability:level (Filename.concat dir name)) in
  let dbs = List.map open_ levels in
  f dbs;
  List.iter (fun (_, db) -> Engine.close db) dbs

(* ---- what is there ---------------------------------------------------------------------------------------------------------- *)

let of_doc doc =
  let names = match Bson.get doc "in" with Some (Array names) -> List.filter_map (function Bson.String s -> Some s | _ -> None) names | _ -> [] in
  (Option.get (Bson.get_int doc "_id"), names)

(* the commits by their databases *)
let check_all what there =
  let has n name = List.mem_assoc n (List.assoc name there) in
  let is_looked_at name = List.mem_assoc name there in
  let check_one name n other =
    if is_looked_at other && not (has n other) then fail (Printf.sprintf "%s: commit %d is in %s, but not in %s" what n name other)
  in
  List.iter (fun (name, commits) -> List.iter (fun (n, names) -> List.iter (check_one name n) names) commits) there

let find db = List.map of_doc (Engine.find db (Engine.collection db "commits") (d []))
let has n db = List.mem_assoc n (find db)

let is_decision name = String.starts_with ~prefix:"commit-" (Filename.basename name)
let has_decision dir = List.exists is_decision (Recorder.names dir)

(* Each of them is opened by itself, one after the other. One that was refused is among the [safe] ones with a minus. *)
let look dir levels ~safe what =
  let commits (name, _) =
    let _, found = Whole.check (Filename.concat dir name) in
    (name, List.map of_doc (Option.value ~default:[] (List.assoc_opt "commits" found)))
  in
  let there = List.map commits (shuffled levels) in
  check_all what there;
  let is_there n = List.exists (fun (_, commits) -> List.mem_assoc n commits) there in
  let one n =
    if n > 0 && not (is_there n) then fail (Printf.sprintf "%s: commit %d has returned and is not there" what n);
    if n < 0 && is_there (-n) then fail (Printf.sprintf "%s: commit %d has been refused, and is there" what (-n))
  in
  List.iter one safe

let none_is_left dir what = if has_decision dir then fail (what ^ ": a decision stays behind")

let is_safe (e : Recorder.event) = e.what = Safe
let safe events ~before = List.filter_map (fun (e : Recorder.event) -> if is_safe e then Some e.at else None) (Array.to_list events) @ before

(* What the system calls the time since it was started. *)
let starts = ref 0
let start_anew () = incr starts; Recorder.run (Printf.sprintf "start %d" !starts)

(* With files that nobody else has. After a power failure nobody needs a decision any more when all of them have been opened. If they were [killed], it is
   needed until somebody writes there again. *)
let look_elsewhere ?(killed = false) files levels ~safe what =
  let dir = Children.directory "elsewhere" in
  Recorder.write_all dir files;
  look dir levels ~safe what;
  if not killed then none_is_left dir what

(* They go on afterwards. *)
let elsewhere ?killed files levels ~safe what =
  look_elsewhere ?killed files levels ~safe what;
  let dir = Children.directory "elsewhere" in
  let pid = Children.fork (fun () -> with_all dir levels (fun dbs -> List.iter (fun (_, db) -> write_alone db) dbs; commit 1_000_000 dbs)) in
  if Children.is_killed (snd (Unix.waitpid [] pid)) then fail "nobody was to be killed";
  let what = what ^ ", and they went on" in
  look dir levels ~safe:(1_000_000 :: safe) what;
  none_is_left dir what

let never_safe levels = List.filter_map (fun (name, level) -> if level = Store.No_sync then Some name else None) levels

(* A power failure after so many of the events. Whatever it leaves of those that are never safe from it, the others need no help from them: so it is nothing. *)
let power_fails ?(how = `Any) ?(go_on = true) ?killed dir levels (files, before) events ~at =
  let events = Array.sub events 0 at in
  let unsafe = never_safe levels in
  let left = List.filter (fun (name, _) -> not (List.mem (Filename.dirname name) unsafe)) (Recorder.left_of how files events) in
  let left = if Random.bool () then Recorder.with_memory_of dir left else left in
  start_anew ();
  let look = if go_on then elsewhere ?killed else look_elsewhere ?killed and levels = List.filter (fun (name, _) -> not (List.mem name unsafe)) levels in
  Recorder.explained (fun () -> look left levels ~safe:(safe events ~before) (Printf.sprintf "a power failure at %d" at));
  left

(* It fails while something is done with a decision, and this often. *)
let fails_while_it_is_decided dir levels state events ~images =
  let at = List.filter (fun k -> (events.(k) : Recorder.event).file = Decision) (List.init (Array.length events) Fun.id) in
  if at <> [] then for _ = 1 to images do ignore (power_fails ~go_on:false dir levels state events ~at:(1 + pick at)) done

(* What was done to these files. Whatever the disk had of that at any moment, it was enough. *)
let recorded ?(levels = []) files =
  Recorder.watch "";
  let events = Recorder.events () in
  Order.check files events ~without:(never_safe levels);
  events

(* ---- every step ---------------------------------------------------------------------------------------------------------------- *)

(* What all of them begin with. Commit 1 is done with. *)
let begun levels =
  let dir = Children.directory "begun" in
  let begin_ db =
    Engine.keep_log db (Some Oplog.usual);
    Engine.ensure_index db (Engine.collection db "others") ~name:"n" ~keys:(d [ ("n", i 1) ]) ~unique:false ~sparse:false;
    for _ = 1 to 10 do write_alone db done
  in
  Recorder.forget ();
  Recorder.watch "";
  start_anew ();
  let pid = Children.fork (fun () -> with_all dir levels (fun dbs -> List.iter (fun (_, db) -> begin_ db) dbs; at_once 1 dbs)) in
  check "they were made" (not (Children.is_killed (snd (Unix.waitpid [] pid))));
  let files = Recorder.read_all dir in
  check "nothing is left of the commit but the databases" (List.for_all (fun (name, _) -> Filename.extension name = ".mdb") files);
  Children.remove dir;
  files

let watched files =
  let dir = Children.directory "watched" in
  Recorder.write_all dir files;
  Recorder.forget ();
  Recorder.watch dir;
  start_anew ();
  dir

(* What was written before it is not on the disk yet, or just comes there. *)
let one_that ~waits step dbs =
  List.iter (fun (_, db) -> write_alone db) dbs;
  Recorder.kill_after step;
  safe_commit 2 dbs ~waits:(Fun.const waits)

let one = one_that ~waits:true

(* None of them waits until its databases have saved the last one. So these have the notes of two, and not each the same ones. *)
let one_after_the_other step dbs =
  let without name = List.remove_assoc name dbs in
  commit 2 dbs;
  Recorder.kill_after step;
  commit 3 (without "c");
  write_alone (List.assoc "a" dbs);
  safe_commit 4 (without "a") ~waits:Random.bool;
  commit 5 dbs;
  safe_commit 6 (without "b")

(* Whose place comes again is still needed by one that was only in the first. *)
let around_again step dbs =
  let without_b = List.remove_assoc "b" dbs in
  commit 2 dbs;
  for n = 3 to 5 do commit n without_b done;
  Recorder.kill_after step;
  commit 6 without_b

(* The first one goes by itself, and those who come meanwhile go together. *)
let many step dbs =
  Recorder.kill_after step;
  let one n = safe_commit n (if Random.bool () then dbs else List.tl (shuffled dbs)) ~how:by_drafts ~waits:Random.bool in
  Eio.Fiber.List.iter one [ 2; 3; 4; 5; 6 ]

let fork_until step dir levels work = Children.fork (fun () -> with_all dir levels (work step))
let some_level () = pick [ Store.Relaxed; Relaxed; Full ]

(* Who goes on writes over the notes that are there, and over those that somebody was to see to who was killed. *)
let some_more _ dbs = for n = 11 to 15 do commit n dbs done

let every_step ?(work = one) ?(go_on = false) ?(at_least = 30) levels ~some ~images =
  let files = begun levels in
  let rec go step =
    let dir = watched files in
    let killed = Children.is_killed (snd (Unix.waitpid [] (fork_until step dir levels work))) in
    let events = Recorder.events () and left = Recorder.read_all dir in
    if go_on && killed then begin
      check "nobody was to be killed" (not (Children.is_killed (snd (Unix.waitpid [] (fork_until 0 dir levels some_more)))));
      none_is_left dir "they went on"
    end;
    ignore (recorded files ~levels);
    let n = Array.length events and what = Printf.sprintf "killed at step %d" step in
    Recorder.explained_by events (fun () -> elsewhere ~killed left levels ~safe:(safe events ~before:[ 1 ]) what);
    List.iter (fun how -> ignore (power_fails ~how dir levels (files, [ 1 ]) events ~at:n)) ([ `Worst; `Gone; `Best ] @ List.init images (Fun.const `Any));
    if killed then go (after step ~some) else step
  in
  check "it takes many steps" (go 1 > at_least)

let%test_unit "two databases" =
  Random.init 1;
  every_step [ ("a", some_level ()); ("b", some_level ()) ] ~some:6 ~images:3

let%test_unit "three databases" =
  Random.init 2;
  every_step [ ("a", some_level ()); ("b", some_level ()); ("c", some_level ()) ] ~some:12 ~images:2

let%test_unit "one after the other" =
  Random.init 9;
  every_step ~work:one_after_the_other ~go_on:true [ ("a", Relaxed); ("b", Relaxed); ("c", Relaxed) ] ~some:24 ~images:2;
  every_step ~work:one_after_the_other ~go_on:true [ ("a", Relaxed); ("b", No_sync); ("c", Relaxed) ] ~some:24 ~images:1;
  every_step ~work:around_again ~go_on:true ~at_least:20 [ ("a", Relaxed); ("b", Relaxed); ("c", Relaxed) ] ~some:8 ~images:1

let decisions events =
  let name (e : Recorder.event) = if is_decision e.name then Some e.name else None in
  List.length (List.sort_uniq String.compare (List.filter_map name (Array.to_list events)))

let%test_unit "many at the same time" =
  Random.init 24;
  let levels = [ ("a", Store.Relaxed); ("b", Relaxed); ("c", Full) ] in
  let dir = watched (begun levels) in
  check "it ended well" (not (Children.is_killed (snd (Unix.waitpid [] (fork_until 0 dir levels many)))));
  check "one by itself, and the others at once" (decisions (Recorder.events ()) = 2);
  every_step ~work:many ~go_on:true levels ~some:12 ~images:2

let a_and_b = [ ("a", Store.Relaxed); ("b", Relaxed) ]

let%test_unit "the power fails, and they go on until it fails again" =
  Random.init 19;
  let levels = ("c", Store.Relaxed) :: a_and_b in
  let run work files =
    let dir = watched files in
    check "it ended well" (not (Children.is_killed (snd (Unix.waitpid [] (fork_until 0 dir levels work)))));
    (dir, recorded files)
  in
  let files = begun levels in
  let _, events = run one_after_the_other files in
  for _ = 1 to or_all 40 12 do
    let until = Array.sub events 0 (Random.int (Array.length events + 1)) in
    let left = Recorder.left_of (pick [ `Any; `Any; `Worst; `Gone; `Best ]) files until in
    let dir, events = Recorder.explained (fun () -> run some_more left) in
    let state = (left, safe until ~before:[ 1 ]) in
    for _ = 1 to 3 do ignore (power_fails ~go_on:false dir levels state events ~at:(Random.int (Array.length events + 1))) done
  done

(* A file of 32 bytes says that it has happened. If it has not all come to the disk, there can be in its place what another one has left, or a part of it. *)
let%test_unit "the power fails while it is decided" =
  Random.init 10;
  let files = begun a_and_b in
  let dir = watched files in
  let one_after_the_other dbs = for n = 2 to 5 do commit n dbs; List.iter (fun (_, db) -> Engine.sync db) dbs done in
  check "it ended well" (not (Children.is_killed (snd (Unix.waitpid [] (Children.fork (fun () -> with_all dir a_and_b one_after_the_other))))));
  fails_while_it_is_decided dir a_and_b (files, [ 1 ]) (recorded files) ~images:(or_all 500 100)

(* As long as its databases have not saved it each by itself, its pages are needed, and those that write next free most of them. *)
let%test_unit "others write at once, and then the power fails" =
  Random.init 4;
  let levels = a_and_b in
  let files = begun levels in
  let dir = watched files in
  (* what is saved because of the first ones leaves a while until the next time *)
  let work dbs =
    let all_write () = List.iter (fun (_, db) -> write_alone db) dbs in
    all_write ();
    Unix.sleepf 0.01;
    safe_commit 2 dbs;
    for _ = 1 to 40 do all_write () done
  in
  check "it ended well" (not (Children.is_killed (snd (Unix.waitpid [] (Children.fork (fun () -> with_all dir levels work))))));
  let events = recorded files in
  let decided = Option.get (Array.find_index (fun (e : Recorder.event) -> e.file = Decision) events) in
  let rec go at = if at <= Array.length events then begin ignore (power_fails dir levels (files, [ 1 ]) events ~at); go (after at ~some:30) end in
  go decided

(* Somebody waits for the disk in b. Another one has read what was written there, and writes something into a by that. *)
let%test_unit "what was only read is there with what was made of it" =
  Random.init 14;
  let levels = [ ("a", Store.Full); ("b", Store.Full) ] in
  let files = begun levels in
  let dir = watched files in
  let made_of n a b =
    if Random.bool () then Engine.in_all [ a; b ] (fun session -> write n [ "a"; "b" ] ~tx:(session a) a)
    else with_drafts [ ("a", a); ("b", b) ] (fun drafts ->
        ignore (find (List.assoc "b" drafts));
        write n [ "a"; "b" ] (List.assoc "a" drafts);
        Engine.commit_drafts (List.map snd drafts) ())
  in
  let round dbs n =
    let a = List.assoc "a" dbs and b = List.assoc "b" dbs in
    let rec until_it_is_seen () = if not (has n b) then begin Eio.Fiber.yield (); until_it_is_seen () end in
    Eio.Fiber.both (fun () -> write n [ "b" ] b) (fun () -> until_it_is_seen (); made_of n a b; Recorder.safe n)
  in
  let work dbs = Recorder.slow 2000; List.iter (round dbs) (List.init 40 (fun k -> 2 + k)) in
  check "it ended well" (not (Children.is_killed (snd (Unix.waitpid [] (Children.fork (fun () -> with_all dir levels work))))));
  Recorder.slow 0;
  let events = recorded files in
  let one k e = if is_safe e then ignore (power_fails ~how:`Worst ~go_on:false dir levels (files, [ 1 ]) events ~at:(k + 1)) in
  Array.iteri one events

let without_the_other levels safe =
  let files = begun levels in
  let dir = watched files in
  let work dbs = for n = 2 to 9 do commit n dbs; if Random.int 3 = 0 then Engine.sync (List.assoc safe dbs) done in
  check "it ended well" (not (Children.is_killed (snd (Unix.waitpid [] (Children.fork (fun () -> with_all dir levels work))))));
  let events = recorded files ~levels in
  let rec go at = if at <= Array.length events then begin ignore (power_fails ~go_on:false dir levels (files, [ 1 ]) events ~at); go (after at ~some:12) end in
  go 0

let%test_unit "with one that is not to be safe" =
  Random.init 15;
  without_the_other [ ("a", Store.Relaxed); ("b", No_sync) ] "a";
  without_the_other [ ("a", Store.No_sync); ("b", Relaxed) ] "b";
  without_the_other [ ("a", Store.Relaxed); ("b", No_sync); ("c", Relaxed) ] "c"

(* ---- when it is decided, and nothing else has happened yet ----------------------------------------------------------------------- *)

(* The other tests may have left directories of more databases there. *)
let without_others () = List.iter (fun name -> Children.remove (Children.directory name)) [ "watched"; "elsewhere" ]

(* The directory, and what a power failure leaves of it if that has come to the disk. *)
let only_decided ?(levels = a_and_b) () =
  let files = begun levels in
  without_others ();
  let dir = watched files in
  Recorder.kill Sent Decision;
  check "it was cut short" (Children.is_killed (snd (Unix.waitpid [] (Children.fork (fun () -> with_all dir levels (commit 2))))));
  (dir, Recorder.left_of `Best files (recorded files ~levels))

let with_one ?(level = Store.Relaxed) dir name f =
  let look () = with_all dir [ (name, level) ] (fun dbs -> f (snd (List.hd dbs))) in
  check name (not (Children.is_killed (snd (Unix.waitpid [] (Children.fork look)))))

let empty ?tx db = List.iter (fun name -> Engine.drop_collection db ?tx name) (Engine.collection_names db)
let is_all_there dir names = List.sort String.compare (Array.to_list (Sys.readdir dir)) = names && not (has_decision dir)

let%test_unit "one is dropped before somebody has come to the other" =
  Random.init 6;
  let drop db =
    check "it has the commit" (has 2 db);
    Engine.keep_log db None;
    empty db;
    check "and goes" (Engine.destroy db)
  in
  let one_goes ~power (first, second) =
    let dir, left = only_decided () in
    if power then begin Recorder.write_all dir left; start_anew () end;
    with_one dir first drop;
    check "but for the decision nothing is left of it" (List.for_all (fun name -> is_decision name || Filename.dirname name = second) (Recorder.names dir));
    check "which the other one needs" (has_decision dir);
    with_one dir second (fun db -> check "to have the commit, too" (has 2 db));
    check "and then it goes, with its directory" (is_all_there dir [ second ]);
    Children.remove dir
  in
  List.iter (fun power -> List.iter (one_goes ~power) [ ("a", "b"); ("b", "a") ]) [ false; true ]

(* As when its last collection moves into the other one. *)
let%test_unit "one is empty after the commit, and goes at once" =
  Random.init 8;
  let files = begun a_and_b in
  let one_goes ~power (from, into) =
    without_others ();
    let dir = watched files in
    let move dbs =
      let db = List.assoc from dbs and other = List.assoc into dbs in
      Engine.keep_log db None;
      Engine.in_all [ db; other ] (fun session -> empty ~tx:(session db) db; write 2 [ into ] ~tx:(session other) other);
      check "it goes" (Engine.destroy db);
      Recorder.safe 2;
      Unix.kill (Unix.getpid ()) Sys.sigkill
    in
    ignore (Unix.waitpid [] (Children.fork (fun () -> with_all dir a_and_b move)));
    let events = recorded files in
    check "it was done" (safe events ~before:[] = [ 2 ]);
    let dir = if power then Children.directory "elsewhere" else dir in
    if power then begin Recorder.write_all dir (Recorder.left_of `Worst files events); start_anew () end;
    with_one dir into (fun db -> check "the other one has the commit" (has 2 db));
    if power then with_one dir from (fun db -> check "the first one is there again, but not what has moved" (Engine.collection_names db = []));
    check "nothing else is left" (is_all_there dir (if power then [ "a"; "b" ] else [ into ]))
  in
  List.iter (fun power -> List.iter (one_goes ~power) [ ("a", "b"); ("b", "a") ]) [ false; true ]

(* As long as the system runs, one that is never safe from a power failure has what is decided, whoever is opened first. *)
let%test_unit "one is opened before the one that is not to be safe" =
  Random.init 18;
  let one levels order =
    let dir, _ = only_decided ~levels () in
    List.iter (fun name -> with_one ~level:(List.assoc name levels) dir name (fun db -> check (name ^ " has the commit") (has 2 db))) order;
    none_is_left dir "they were opened"
  in
  let either levels = List.iter (one levels) [ [ "a"; "b" ]; [ "b"; "a" ] ] in
  either [ ("a", Store.Relaxed); ("b", No_sync) ];
  either [ ("a", Store.No_sync); ("b", Relaxed) ]

(* What copies of all of them do is in each of the other tests. *)
let%test_unit "one of them is copied" =
  Random.init 7;
  let has_notes file = String.exists (fun c -> c <> '\000') (String.sub (Option.get (Recorder.read_file file)) 1024 (4 * 768)) in
  let go_on n db = write n [ "c" ] db; Engine.sync db; write_alone db in
  let with_a_copy ~power =
    let dir, left = only_decided () in
    if power then begin Recorder.write_all dir left; start_anew () end;
    let copy_into dir' name =
      Unix.mkdir (Filename.concat dir' name) 0o700;
      Recorder.write_all (Filename.concat dir' name) (Recorder.read_all (Filename.concat dir "b"))
    in
    let apart = Children.directory "apart" in
    copy_into dir "c";
    copy_into apart "c";
    with_one dir "c" (fun db -> check "beside the others it has the commit" (has 2 db); go_on 3 db);
    with_one apart "c" (fun db -> check "elsewhere it is as it was before" (has 1 db && not (has 2 db)); go_on 3 db);
    List.iter (fun dir -> with_one dir "c" (fun db -> check "each goes on by itself" (has 3 db))) [ dir; apart ];
    with_one dir "a" (fun db -> check "the first of the others has it" (has 2 db));
    check "the second one needs the decision still" (has_decision dir);
    let backup db =
      check "and has the commit with it" (has 2 db);
      check "a backup" (has_notes (Filename.concat dir "b/data.mdb"));
      Engine.backup db ~compact:false (Filename.concat dir "d");
      check "knows nothing of it" (not (has_notes (Filename.concat dir "d/data.mdb")))
    in
    with_one dir "b" backup;
    check "which is over then" (not (has_decision dir));
    with_one dir "d" (fun db -> check "the backup has it, too" (has 2 db));
    List.iter Children.remove [ dir; apart ]
  in
  List.iter (fun power -> with_a_copy ~power) [ false; true ]

(* Who opens them after a power failure can be killed, too, and then the power fails again. *)
let%test_unit "killed while they come back" =
  Random.init 5;
  let levels = a_and_b in
  let _, files = only_decided () in
  let rec go step =
    let dir = watched files in
    let open_ step = Children.is_killed (snd (Unix.waitpid [] (Children.fork (fun () -> Recorder.kill_after step; with_all dir levels ignore)))) in
    let killed = open_ step in
    check "the next one opens them" (not (open_ 0));
    let events = recorded files in
    let n = Array.length events in
    let fails ?how at = ignore (power_fails ?how dir levels (files, [ 1; 2 ]) events ~at) in
    fails ~how:`Gone n;
    List.iter fails (n :: List.init 5 (fun _ -> Random.int n));
    if killed then go (after step ~some:3) else step
  in
  check "it takes some steps" (go 1 > 10)

(* ---- while another process has them open, too ------------------------------------------------------------------------------------ *)

let looks dbs what = with_drafts dbs (fun drafts -> check_all what (List.map (fun (name, draft) -> (name, find draft)) drafts))

(* It uses the pages again that nobody needs. *)
let go_on dbs n =
  (match Random.int 4 with
   | 0 -> looks dbs "who reads"
   | 1 -> write_alone (snd (pick dbs)); looks dbs "who writes into one"
   | 2 -> ignore (find (snd (pick dbs))); looks dbs "who reads one"
   | _ -> commit n (some_of dbs); looks dbs "who writes into several");
  List.iter (fun (_, db) -> for _ = 1 to Random.int 12 do write_alone db done) dbs;
  if Random.bool () then commit (n + 1) dbs;
  looks dbs "who has gone on"

let wait file = ignore (Unix.read file (Bytes.create 1) 0 1)
let tell file = ignore (Unix.write_substring file "x" 0 1)

let while_another levels =
  let files = begun levels in
  let rec go step =
    let dir = watched files and is_open, opened = Unix.pipe () and is_over, over = Unix.pipe () in
    let other = Children.fork (fun () -> with_all dir levels (fun dbs -> tell opened; wait is_over; go_on dbs 3)) in
    wait is_open;
    let killed = Children.is_killed (snd (Unix.waitpid [] (fork_until step dir levels one))) in
    Recorder.kill_after 0;
    tell over;
    check "the other one goes on" (not (Children.is_killed (snd (Unix.waitpid [] other))));
    List.iter Unix.close [ is_open; opened; is_over; over ];
    let events = recorded files in
    Recorder.explained_by events (fun () -> elsewhere ~killed (Recorder.read_all dir) levels ~safe:(safe events ~before:[ 1 ]) "another one went on");
    for _ = 1 to 2 do ignore (power_fails dir levels (files, [ 1 ]) events ~at:(Random.int (Array.length events + 1))) done;
    fails_while_it_is_decided dir levels (files, [ 1 ]) events ~images:10;
    if killed then go (after step ~some:8)
  in
  go 1

let%test_unit "another process goes on" =
  Random.init 3;
  while_another [ ("a", some_level ()); ("b", some_level ()) ]

(* The first one is killed when it is decided, and by then the second one waits to write into b. So one of its threads puts in place there what was decided, and
   as long as that takes another one reads. *)
let%test_unit "whoever reads several sees nothing of it before all of them have it" =
  let dir = watched (begun a_and_b) in
  let is_open, opened = Unix.pipe () and is_waiting, waits = Unix.pipe () and is_ready, ready = Unix.pipe () and may_go_on, go_on = Unix.pipe () in
  let first dbs = Recorder.meanwhile ready may_go_on; commit 2 dbs in
  let second dbs =
    let b_is_at_it, at_it = Unix.pipe () and b_may_go_on, let_b_go_on = Unix.pipe () in
    tell opened;
    wait is_ready;
    Recorder.meanwhile at_it b_may_go_on;
    let read () =
      tell waits;
      wait b_is_at_it;
      let go_on_soon () = Eio_unix.sleep 0.05; tell let_b_go_on in
      Eio.Fiber.both (fun () -> Fun.protect (fun () -> looks dbs "while b is put in place") ~finally:(fun () -> tell let_b_go_on)) go_on_soon
    in
    Eio.Fiber.both (fun () -> write_alone (List.assoc "b" dbs)) read;
    check "it is in both" (List.for_all (fun (_, db) -> has 2 db) dbs)
  in
  let second = Children.fork (fun () -> with_all dir a_and_b second) in
  wait is_open;
  let first = Children.fork (fun () -> with_all dir a_and_b first) in
  wait is_waiting;
  Recorder.kill Sent Decision;
  tell go_on;
  check "the first one was killed" (Children.is_killed (snd (Unix.waitpid [] first)));
  check "all was well for the second one" (snd (Unix.waitpid [] second) = WEXITED 0);
  List.iter Unix.close [ is_open; opened; is_waiting; waits; is_ready; ready; may_go_on; go_on ]

(* Somebody was killed when it was decided, and something else has spoilt what was left in b. *)
let%test_unit "it cannot be read what was decided" =
  Random.init 20;
  let dir = watched (begun a_and_b) and is_open, opened = Unix.pipe () and is_over, over = Unix.pipe () in
  let is_refused f = match f () with () -> false | exception Store.Disk_failed _ -> true in
  let other dbs =
    let a = List.assoc "a" dbs and b = List.assoc "b" dbs in
    tell opened;
    wait is_over;
    check "nobody goes on as if nothing had been decided" (is_refused (fun () -> write_alone b) && is_refused (fun () -> write_alone b));
    write_alone a;
    check "the other one has it" (has 2 a)
  in
  let other = Children.fork (fun () -> with_all dir a_and_b other) in
  wait is_open;
  Recorder.kill Sent Decision;
  check "it was cut short" (Children.is_killed (snd (Unix.waitpid [] (Children.fork (fun () -> with_all dir a_and_b (commit 2))))));
  let file = Unix.openfile (Filename.concat dir "b/data.mdb") [ O_WRONLY ] 0 in
  ignore (Unix.lseek file 1024 SEEK_SET);
  ignore (Unix.write file (Bytes.make (4 * 768) '\000') 0 (4 * 768));
  Unix.close file;
  tell over;
  check "the other one goes on" (not (Children.is_killed (snd (Unix.waitpid [] other))));
  List.iter Unix.close [ is_open; opened; is_over; over ]

(* The first of two has done so many steps when the second one comes, which does so many until the first one goes on. In the middle of a commit nobody else can
   write, but whoever wants something to be safe saves what is there. *)
let two_meet levels (files, before) (first, second) =
  let dir = watched files and are_open, opened = Unix.pipe () and begins, begin_ = Unix.pipe () in
  let if_it_can f = try f () with Query.Refused.Refused (112, _) -> () in
  let one number work =
    Children.fork (fun () -> Recorder.number number; with_all dir levels (fun dbs -> tell opened; wait begins; if_it_can (fun () -> work dbs)))
  in
  let commits dbs = List.iter (fun (_, db) -> write_alone db) dbs; safe_commit 2 dbs in
  let saves dbs = List.iter (fun (_, db) -> Engine.sync db) (shuffled dbs); go_on dbs 3 in
  let both = [ one 1 commits; one 2 saves ] in
  List.iter (fun _ -> wait are_open) both;
  Recorder.take_turns first second;
  List.iter (fun _ -> tell begin_) both;
  List.iter (fun pid -> check "it ended well" (not (Children.is_killed (snd (Unix.waitpid [] pid))))) both;
  List.iter Unix.close [ are_open; opened; begins; begin_ ];
  let events = recorded files in
  let what = Printf.sprintf "%d steps, and then %d of the other one" first second in
  Recorder.explained_by events (fun () -> look_elsewhere (Recorder.read_all dir) levels ~safe:(safe events ~before) what);
  for _ = 1 to 4 do ignore (power_fails ~go_on:false dir levels (files, before) events ~at:(Random.int (Array.length events + 1))) done;
  fails_while_it_is_decided dir levels (files, before) events ~images:8

let most_steps = (70, 30)

let%test_unit "two processes meet somewhere" =
  Random.init 11;
  let levels = [ ("a", some_level ()); ("b", some_level ()) ] in
  let state = (begun levels, [ 1 ]) in
  for _ = 1 to or_all 40 15 do two_meet levels state (1 + Random.int (fst most_steps), 1 + Random.int (snd most_steps)) done

(* ---- a disk that fails ------------------------------------------------------------------------------------------------------------- *)

let rec is_failure = function
  | Store.Disk_failed _ -> true
  | Eio.Exn.Multiple l -> List.for_all (fun (e, _) -> is_failure e) l
  | _ -> false

(* What is there can be safe all the same, if the others have it. *)
let has_failed (_, db) = match Engine.in_all [ db ] ignore with () -> false | exception e when is_failure e -> true

(* Whoever hears of that sees that all of them have it, or that none has, and then none ever will. If they have it, it is about one of them. *)
let perhaps n dbs f =
  let is_there () = List.exists (fun (_, db) -> has n db) dbs in
  (try f n dbs with e when is_failure e -> if is_there () then check "one of them has failed" (List.exists has_failed dbs) else Recorder.safe (-n));
  looks dbs "where it has happened"

let five from dbs =
  for n = from to from + 4 do
    List.iter (fun (_, db) -> try write_alone db with e when is_failure e -> ()) dbs;
    perhaps n dbs safe_commit
  done

let ends pid = check "it ended by itself" (not (Children.is_killed (snd (Unix.waitpid [] pid))))
let in_spite_of_it dir levels work = Children.fork (fun () -> try with_all dir levels work with e when is_failure e -> ())

(* The disk fails once, and from then on it says that all is well. When all have ended, the next one begins with what was certain before. Says whether it
   has failed. *)
let go_on_afterwards dir levels files what ~images =
  let first = Array.length (Recorder.events ()) in
  Recorder.explained_by (Recorder.events ()) (fun () -> ends (Children.fork (fun () -> with_all dir levels (five 100))));
  let events = Recorder.explained_by (Recorder.events ()) (fun () -> recorded files ~levels) in
  let safe = safe events ~before:[ 1 ] in
  Recorder.explained_by events (fun () -> look_elsewhere ~killed:true (Recorder.read_all dir) levels ~safe what);
  let failed = Array.find_index (fun (e : Recorder.event) -> e.what = Failed) events in
  let near at = min (Array.length events) (at + 1 + Random.int (max 1 (first - at))) in
  let some _ = match failed with Some at when Random.bool () -> near at | _ -> Random.int (Array.length events + 1) in
  List.iter (fun at -> ignore (power_fails ~go_on:false ~killed:true dir levels (files, [ 1 ]) events ~at)) (List.init images some);
  failed <> None

let%test_unit "the disk fails once" =
  Random.init 16;
  let every levels =
    let files = begun levels in
    let rec go time =
      let dir = watched files in
      (* then what is saved and what is decided are on their way at the same time *)
      Recorder.slow (pick [ 0; 0; 1000 ]);
      ends (in_spite_of_it dir levels (fun dbs -> Recorder.fail_after time ~times:1; five 2 dbs));
      Recorder.slow 0;
      if go_on_afterwards dir levels files (Printf.sprintf "time %d has failed" time) ~images:4 then go (after time ~some:9) else time
    in
    check "it is told many times" (go 1 > 20)
  in
  every [ ("a", Full); ("b", Full) ];
  every [ ("a", Relaxed); ("b", Relaxed); ("c", Relaxed) ];
  every [ ("a", No_sync); ("b", Relaxed); ("c", Full) ]

(* Whoever observes one that has not failed hears of all that comes there. *)
let with_observers dbs f =
  let observed ((_, db) as it) =
    let heard = ref [] and before = find db in
    let note = function Backend.Inserted doc -> heard := of_doc doc :: !heard | _ -> () in
    (it, before, heard, Engine.watch db (Engine.collection db "commits") note)
  in
  let all = List.map observed dbs in
  f ();
  let hears ((name, db), before, heard, stop) =
    let is_told () = List.for_all (fun it -> List.mem it before || List.mem it !heard) (find db) in
    let rec soon tries = is_told () || (tries > 0 && begin Eio_unix.sleep 0.01; soon (tries - 1) end) in
    if not (has_failed (name, db)) then check ("all is told of " ^ name) (soon 500);
    stop ()
  in
  List.iter hears all

(* What is saved for one, and what the next ones write, are on their way at the same time. *)
let%test_unit "the disk fails while many are at it" =
  Random.init 23;
  let one dbs n = perhaps n (List.tl (shuffled dbs)) by_drafts; perhaps (n + 10) dbs by_drafts in
  let many dbs () = Eio.Fiber.List.iter (one dbs) [ 2; 3; 4; 5; 6 ] in
  let every levels =
    let files = begun levels in
    let rec go time =
      let dir = watched files in
      Recorder.slow 1000;
      ends (in_spite_of_it dir levels (fun dbs -> Recorder.fail_after time ~times:1; with_observers dbs (many dbs)));
      Recorder.slow 0;
      if go_on_afterwards dir levels files (Printf.sprintf "time %d has failed" time) ~images:3 then go (after time ~some:9) else time
    in
    check "it is told many times" (go 1 > 10)
  in
  every [ ("a", Full); ("b", Full); ("c", Full) ];
  every [ ("a", Relaxed); ("b", Full); ("c", Relaxed) ]

(* When something is decided, and then when that is taken back. It can be on the disk nevertheless, and only one of them writes after that. *)
let%test_unit "the disk fails twice" =
  Random.init 22;
  let files = begun a_and_b in
  let writes db = try write_alone db; Engine.sync db with e when is_failure e -> () in
  for time = 1 to 8 do
    for _ = 1 to or_all 4 2 do
      let dir = watched files in
      ends (in_spite_of_it dir a_and_b (fun dbs -> Recorder.fail_after time ~times:2; perhaps 2 dbs commit; writes (snd (pick dbs))));
      ignore (go_on_afterwards dir a_and_b files (Printf.sprintf "time %d and the next have failed" time) ~images:6)
    done
  done

(* It fails when it is decided, and the process is killed on its way from there. Whoever is opened first, the other one has what it needs. *)
let%test_unit "the disk fails for the one that is to be safe" =
  Random.init 21;
  let every levels =
    let files = begun levels in
    let is_killed step =
      let dir = watched files in
      let work dbs = Recorder.fail_after (pick [ 4; 5; 1 + Random.int 6 ]) ~times:1; Recorder.kill_after step; perhaps 2 dbs commit in
      let killed = Children.is_killed (snd (Unix.waitpid [] (in_spite_of_it dir levels work))) in
      Recorder.kill_after 0;
      let events = Recorder.events () in
      Recorder.explained_by events (fun () -> look dir levels ~safe:(safe events ~before:[ 1 ]) (Printf.sprintf "killed at step %d" step));
      killed
    in
    let steps = or_all 90 30 in
    check "it takes many steps" (List.length (List.filter is_killed (List.init steps (fun n -> 1 + (n * 30 / steps)))) > steps / 3)
  in
  every [ ("a", Relaxed); ("b", No_sync) ];
  every [ ("a", No_sync); ("b", Relaxed) ];
  every [ ("a", Relaxed); ("b", Relaxed) ]

(* The first one is killed in the middle of a commit, and the second one, who has them open, brings that to its end. The disk fails for one of the two, and for
   the first one it does so just before that one is killed. The third one comes while the second one is still there. *)
let%test_unit "the disk fails for who goes on" =
  Random.init 17;
  let levels = [ ("a", some_level ()); ("b", some_level ()) ] in
  let files = begun levels in
  let one () =
    let for_the_first = Random.bool () in
    let step = 1 + Random.int 60 and time = pick [ 5; 6; 1 + Random.int 8 ] in
    let dir = watched files and is_there, there = Unix.pipe () and may_go_on, go_on = Unix.pipe () in
    let fails () = Recorder.fail_after time ~times:1 in
    let second dbs = tell there; wait may_go_on; if not for_the_first then fails (); five 20 dbs; tell there; wait may_go_on in
    let second = in_spite_of_it dir levels second in
    wait is_there;
    let fails_and_dies dbs = fails (); Recorder.kill Failed Decision; perhaps 2 dbs commit in
    ignore (Unix.waitpid [] (if for_the_first then in_spite_of_it dir levels fails_and_dies else fork_until step dir levels one));
    Recorder.kill_after 0;
    tell go_on;
    wait is_there;
    ends (in_spite_of_it dir levels (five 30));
    tell go_on;
    ends second;
    List.iter Unix.close [ is_there; there; may_go_on; go_on ];
    let first = if for_the_first then "when that has failed" else Printf.sprintf "at step %d" step in
    let what = Printf.sprintf "time %d fails, and the first one was killed %s" time first in
    ignore (go_on_afterwards dir levels files what ~images:3)
  in
  for _ = 1 to or_all 50 15 do one () done

(* While the disk is told to save one that nobody else saves, another process is killed in the middle of a commit, and then the disk fails. Whoever opens it
   next writes all of it again, and does not forget what was decided. *)
let%test_unit "the disk fails for one that is not to be safe" =
  Random.init 24;
  let every levels =
    let files = begun levels and decided = ref 0 in
    let is_unsafe (_, db) = Engine.durability db = No_sync in
    let rec go step =
      let dir = watched files and is_there, there = Unix.pipe () and may_go_on, go_on = Unix.pipe () in
      let fails dbs =
        Recorder.meanwhile there may_go_on;
        Recorder.fail_after 2 ~times:1;
        Engine.sync (snd (List.find is_unsafe dbs))
      in
      let saves = in_spite_of_it dir levels fails in
      wait is_there;
      let killed = Children.is_killed (snd (Unix.waitpid [] (fork_until step dir levels (one_that ~waits:false)))) in
      Recorder.kill_after 0;
      if killed && has_decision dir then incr decided;
      tell go_on;
      ends saves;
      List.iter Unix.close [ is_there; there; may_go_on; go_on ];
      let events = Recorder.events () in
      check "the disk has failed" (Array.exists (fun (e : Recorder.event) -> e.what = Failed) events);
      let what = Printf.sprintf "killed at step %d, and then the disk has failed" step in
      Recorder.explained_by events (fun () -> look dir levels ~safe:(safe events ~before:[ 1 ]) what);
      if killed then go (step + 1)
    in
    go 1;
    check "it was decided now and then" (!decided > 3)
  in
  every [ ("a", Relaxed); ("b", No_sync) ];
  every [ ("a", No_sync); ("b", Full) ];
  every [ ("a", No_sync); ("b", No_sync) ]

(* ---- many at the same time --------------------------------------------------------------------------------------------------------- *)

let processes = ref 0

let works dir levels =
  incr processes;
  let mine = !processes * 30_000 in
  Children.fork (fun () ->
      with_all dir levels (fun dbs ->
          let one n =
            match if Random.int 3 = 0 then [ pick dbs ] else some_of dbs with
            | [ (_, db) ] -> write_alone db
            | some -> ( match safe_commit n some ~waits:(fun () -> Random.int 5 = 0) with () -> () | exception Query.Refused.Refused (112, _) -> ())
          in
          let client k =
            for n = 1 to 9_999 do
              one (mine + (k * 10_000) + n);
              if Random.int 20 = 0 then looks dbs "while others write";
              if Random.int 3 = 0 then Eio_unix.sleep (Random.float 0.0005)
            done
          in
          Eio.Fiber.List.iter client [ 0; 1; 2 ]))

let moments =
  Recorder.
    [ (Written, Data); (Sent, Data); (Order_begun, Data); (Order_done, Data); (Written, Decision); (Written, Decision); (Names_done, Data); (Sent, Decision);
      (Written, Sync); (Sync_done, Sync); (Removed, Decision) ]

let session levels (files, before) ~times ~images =
  let dir = watched files in
  Recorder.slow (pick [ 0; 1000; 10_000 ]);
  Children.some_die (works dir) [ levels; levels; levels ] ~moments ~times;
  Recorder.slow 0;
  let events = recorded files in
  elsewhere ~killed:true (Recorder.read_all dir) levels ~safe:(safe events ~before) "all were killed";
  let failure () =
    let at = Random.int (Array.length events + 1) in
    (power_fails dir levels (files, before) events ~at, safe (Array.sub events 0 at) ~before)
  in
  for _ = 1 to images do ignore (failure ()) done;
  fails_while_it_is_decided dir levels (files, before) events ~images:(5 * images);
  failure ()

let simulate seed ~sessions ~times ~images =
  Random.init seed;
  let levels = [ ("a", some_level ()); ("b", some_level ()); ("c", some_level ()) ] in
  match List.fold_left (fun state _ -> session levels state ~times ~images) (begun levels, [ 1 ]) (List.init sessions Fun.id) with
  | _ -> ()
  | exception e -> Printf.eprintf "seed %d\n%!" seed; raise e

let%test_unit "some are killed, then the power fails" = List.iter (fun seed -> simulate seed ~sessions:2 ~times:6 ~images:10) [ 1; 2 ]

(* "test_together.exe soak 1 100" is a long run, with these seeds, and "test_together.exe meet 1" one where two processes meet everywhere *)
let () =
  match Sys.argv with
  | [| _; "meet"; seed |] ->
    Random.init (int_of_string seed);
    let levels = [ ("a", some_level ()); ("b", some_level ()) ] in
    let state = (begun levels, [ 1 ]) in
    for first = 1 to fst most_steps do
      for second = 1 to snd most_steps do two_meet levels state (first, second) done;
      Printf.printf "%d %!" first
    done;
    print_newline ()
  | [| _; "soak"; from; seeds |] ->
    let from = int_of_string from in
    for seed = from to from + int_of_string seeds - 1 do
      simulate seed ~sessions:4 ~times:10 ~images:30;
      while_another [ ("a", some_level ()); ("b", some_level ()) ];
      Printf.printf "%d %!" seed
    done;
    print_newline ()
  | _ -> exit (run ())
