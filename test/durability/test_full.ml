(* The system refuses to write something, at each place where something is written: one time, or each time from there on. If the disk is full, what was asked for is
   refused and nothing of it is there, or it is done. Reading goes on all the time, and writing as soon as there is room. If the disk cannot be written to,
   nothing more is written until the database is opened anew. *)
include Hunt_unit

let d = Bson.doc
let i = Bson.int
let text size = Bson.str (String.make size 't')

(* Eio and forks do not go together *)
let in_child f = check "it ended well" (not (Children.is_killed (snd (Unix.waitpid [] (Children.fork (fun () -> Eio_main.run (fun _ -> f ())))))))

let new_directory () =
  Children.remove (Children.directory "full");
  let dir = Children.directory "full" in
  Recorder.forget ();
  Recorder.watch dir;
  dir

let with_all dir levels f =
  Eio.Switch.run @@ fun sw ->
  let open_ (name, level) = (name, Engine.open_ ~sw ~name ~durability:level (Filename.concat dir name)) in
  let dbs = List.map open_ levels in
  f dbs;
  List.iter (fun (_, db) -> Engine.close db) dbs

type result = Done | Refused | Failed

let result f =
  match f () with
  | () -> Done
  | exception (Store.Full_disk | Sys_error _) -> Refused
  | exception Store.Disk_failed _ -> Failed

let rec wait_until what f tries = if not (f ()) then if tries = 0 then failwith what else begin Eio_unix.sleep 0.01; wait_until what f (tries - 1) end

(* [f] at each place, and what has to be true while the disk is full, and then. Gives how many places there are. *)
let places what f ~meanwhile ~sound =
  let rec go times n =
    let explained g =
      try g () with e -> failwith (Printf.sprintf "%s, and write %d is refused%s: %s" what n (if times > 1 then ", and all after it" else "") (Printexc.to_string e))
    in
    Recorder.refuse_after n ~times ~is_full:true;
    let result = explained (fun () -> let result = result f in meanwhile result; result) in
    let refusals = Recorder.refusals () in
    explained (fun () -> sound result);
    if refusals > 0 then go times (n + 1 + (n / 20)) else n - 1
  in
  let one_time = go 1 1 in
  one_time + go max_int 1

let each what f ~meanwhile ~sound = if places what f ~meanwhile ~sound = 0 then failwith (what ^ ": nothing is written")

(* ---- one database ------------------------------------------------------------------------------------------------------------ *)

let document n = d [ ("_id", i n); ("n", i (n * 7919 mod 100)); ("t", text (n mod 5 * 700)) ]
let all db c = List.sort compare (List.map Codec.encode (Engine.find db c (d [])))

let goes_on db =
  let c = Engine.collection db "others" in
  ignore (Engine.insert db c (document 1));
  if Engine.remove db c (d [ ("_id", i 1) ]) <> 1 then failwith "it is not there"

let begun db =
  let c = Engine.collection db "c" in
  Engine.keep_log db (Some Oplog.usual);
  List.iter (Result.iter_error raise) (Engine.insert_many db c (List.init 200 document));
  Engine.ensure_index db c ~name:"n" ~keys:(d [ ("n", i 1) ]) ~unique:false ~sparse:false

let numbers = ref 1000
let new_number () = incr numbers; !numbers

let works =
  let one db c () = ignore (Engine.insert db c (document (new_number ()))) in
  let large db c () = ignore (Engine.insert db c (d [ ("_id", i (new_number ())); ("t", text 300_000) ])) in
  let all db c () = ignore (Engine.update db c ~multi:true ~upsert:false (d []) (d [ ("$inc", d [ ("all", i 1) ]) ])) in
  let together db c () =
    Engine.in_all [ db ] (fun session ->
        for _ = 1 to 20 do ignore (Engine.insert db ~tx:(session db) c (document (new_number ()))) done;
        ignore (Engine.remove db ~tx:(session db) ~multi:true c (d [ ("n", i (Random.int 100)) ])))
  in
  let draft db _ () =
    let draft = Engine.draft db in
    Fun.protect ~finally:(fun () -> Engine.end_draft draft) (fun () ->
        ignore (Engine.insert draft (Engine.collection draft "c") (document (new_number ())));
        Engine.commit_draft draft ())
  in
  [ ("one", one); ("a large one", large); ("an update of all", all); ("several at once", together); ("a draft", draft) ]

let levels = [ Store.Relaxed; Full; No_sync ]

let%test_unit "one is refused, and nothing else" =
  let at level =
    let dir = new_directory () in
    let work dbs =
      let db = snd (List.hd dbs) in
      let c = begun db; Engine.collection db "c" in
      let one (what, f) =
        let before = ref (all db c) in
        let as_told result = if result <> (if all db c = !before then Refused else Done) then failwith "that is not what was told" in
        each what (f db c) ~meanwhile:as_told ~sound:(fun result -> as_told result; before := all db c; goes_on db)
      in
      List.iter one works;
      let make () = Engine.ensure_index db c ~name:"t" ~keys:(d [ ("t", i 1) ]) ~unique:false ~sparse:false in
      let is_gone () = not (List.mem "t" (Engine.index_names ~unfinished:true c)) in
      each "an index" make ~meanwhile:ignore ~sound:(fun result ->
          if result = Done then Engine.drop_index db c ~name:"t";
          (* what there is of one that was not finished goes a moment later *)
          wait_until "a part of an index is left" is_gone 1000;
          goes_on db)
    in
    Random.init 1;
    in_child (fun () -> with_all dir [ ("a", level) ] work);
    ignore (Whole.check ~logged:true (Filename.concat dir "a"))
  in
  List.iter at levels

(* What was on the disk is there again when it is opened anew, and nothing of what has failed. *)
let%test_unit "the disk cannot be written to" =
  let at level =
    let dir = Filename.concat (new_directory ()) "a" in
    let with_db f = Eio.Switch.run (fun sw -> f (Engine.open_ ~sw ~durability:level dir)) in
    let rec go what f n =
      let first db =
        let c = Engine.collection db "c" in
        Engine.sync db;
        let before = all db c in
        Recorder.refuse_after n ~times:1 ~is_full:false;
        let result = result (f db c) and is_refused = Recorder.refusals () > 0 in
        let what = Printf.sprintf "%s, and write %d fails: " what n in
        check (what ^ "that is told") (result = if is_refused then Failed else Done);
        let there = all db c in
        if is_refused then begin
          check (what ^ "nothing of it is there") (there = before);
          check (what ^ "nothing more is written") (match goes_on db with () -> false | exception Store.Disk_failed _ -> true)
        end;
        (try Engine.close db with Store.Disk_failed _ -> check "it has failed" is_refused);
        (what, there, is_refused)
      in
      let what, there, is_refused = with_db first in
      with_db (fun db -> check (what ^ "it is as it was") (all db (Engine.collection db "c") = there); goes_on db; Engine.close db);
      if is_refused then go what f (n + 1 + (n / 5))
    in
    Random.init 2;
    in_child (fun () ->
        with_db (fun db -> begun db; Engine.close db);
        List.iter (fun (what, f) -> go what f 1) works);
    ignore (Whole.check ~logged:true dir)
  in
  List.iter at levels

(* ---- one commit of several ------------------------------------------------------------------------------------------------------- *)

let write n ?tx db = ignore (Engine.insert db ?tx (Engine.collection db "commits") (d [ ("_id", i n); ("t", text (n mod 3 * 1500)) ]))
let has n (_, db) = Engine.count db (Engine.collection db "commits") (d [ ("_id", i n) ]) = 1

let by_drafts n dbs =
  let _, states = Engine.now (List.map snd dbs) in
  let drafts = List.map (fun (_, db) -> Engine.draft ~at:(List.assq db states) db) dbs in
  Fun.protect ~finally:(fun () -> List.iter Engine.end_draft drafts) (fun () -> List.iter (fun draft -> write n draft) drafts; Engine.commit_drafts drafts ())

let commit n dbs =
  if n mod 2 = 0 then by_drafts n dbs else Engine.in_all (List.map snd dbs) (fun session -> List.iter (fun (_, db) -> write n ~tx:(session db) db) dbs)

(* It is there in each of them, or in none. If it was decided and one of them had no room for the last page, that is told as a failure, and this one has it as soon
   as there is some. *)
let is_as_told ~is_over dbs (n, result) =
  let there = List.length (List.filter (has n) dbs) in
  let is_right = match result with Done -> there = List.length dbs | Refused -> there = 0 | Failed -> if is_over then there = List.length dbs else there > 0 in
  if not is_right then failwith (Printf.sprintf "commit %d is in %d of them, and that is not what was told" n there)

let no_decision_is_left dir dbs =
  List.iter (fun (_, db) -> Engine.sync db) dbs;
  let is_one name = String.starts_with ~prefix:"commit-" (Filename.basename name) in
  wait_until "a decision is left" (fun () -> not (List.exists is_one (Recorder.names dir))) 1000

let several = [ [ ("a", Store.Relaxed); ("b", Relaxed); ("c", Relaxed) ]; [ ("a", Store.No_sync); ("b", Relaxed); ("c", Full) ] ]

let%test_unit "a commit of several is refused, or there in all of them" =
  let at levels =
    let dir = new_directory () in
    let work dbs =
      let results = ref [] in
      let note n f = results := (n, result f) :: !results in
      let looked_at ~is_over _ = List.iter (is_as_told ~is_over dbs) !results in
      let every what f =
        each what (fun () -> results := []; f ()) ~meanwhile:(looked_at ~is_over:false) ~sound:(fun _ ->
            List.iter (fun (_, db) -> goes_on db) dbs;
            looked_at ~is_over:true ())
      in
      let one () = let n = new_number () in note n (fun () -> commit n dbs) in
      let many () = Eio.Fiber.List.iter (fun n -> note n (fun () -> by_drafts n dbs)) (List.init 4 (fun _ -> new_number ())) in
      every "one at a time" one;
      every "many at a time" many;
      no_decision_is_left dir dbs
    in
    Random.init 3;
    in_child (fun () -> with_all dir levels work);
    List.iter (fun (name, _) -> ignore (Whole.check (Filename.concat dir name))) levels
  in
  List.iter at several

(* A power failure has left decisions that somebody needs, or whose marks are lost, or nothing that has to be done. *)
let%test_unit "it is full when they are opened" =
  let has_written = Children.directory "full" ^ "-has-written" in
  let levels = [ ("a", Store.Relaxed); ("b", Relaxed) ] in
  let numbers dbs = List.map (fun (_, db) -> List.sort compare (Engine.distinct db (Engine.collection db "commits") "_id" (d []))) dbs in
  let one seed =
    Random.init seed;
    let dir = new_directory () in
    in_child (fun () -> with_all dir levels (fun dbs -> for n = 1 to 6 do commit n dbs; if Random.int 3 = 0 then Eio_unix.sleep 0.1 done));
    let left = Recorder.explained (fun () -> Recorder.left_of `Any [] (Recorder.events ())) in
    let left = List.filter (fun (name, _) -> Filename.dirname name <> ".") left in
    let work () =
      let start_anew = let n = ref 0 in fun () -> incr n; Recorder.write_all dir left; Recorder.run (Printf.sprintf "start %d" !n) in
      let expected = ref [] in
      let open_them () = with_all dir levels (fun dbs -> expected := numbers dbs) in
      start_anew ();
      open_them ();
      let expected = !expected in
      if List.nth expected 0 <> List.nth expected 1 then failwith "a commit is in one of them only";
      start_anew ();
      let is_as_it_was _ =
        with_all dir levels (fun dbs ->
            if numbers dbs <> expected then failwith "they have other commits";
            for n = 11 to 15 do commit n dbs done;
            no_decision_is_left dir dbs);
        start_anew ()
      in
      if places "opening" open_them ~meanwhile:ignore ~sound:is_as_it_was > 0 then Out_channel.with_open_text has_written (fun _ -> ())
    in
    in_child work
  in
  List.iter one (List.init 7 Fun.id);
  check "some have written something" (Sys.file_exists has_written);
  Sys.remove has_written

let () = exit (run ())
