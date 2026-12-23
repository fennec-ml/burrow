(* That many streams share the reading of a log must not be seen in what any of them tells. *)

open Support
module Engine = Burrow.Engine
module Databases = Burrow.Databases

let with_databases ?(durability = Burrow.Store.No_sync) ?(dir = directory ()) ?patience f =
  Eio_main.run @@ fun env ->
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 60. @@ fun () ->
  Eio.Switch.run @@ fun sw -> f (Databases.at ~sw ~durability dir) (Listeners.make ?patience ~sw ())

let insert dbs db id = let e = Databases.get dbs db in ignore (Engine.insert e (Engine.collection e "c") (d [ ("_id", i id) ]))

type asked = { db : string; collection : string option; options : (string * Bson.t) list; collation : Bson.t option; stages : (string * Bson.t) list }

let ask ?(db = "t") ?collection ?(options = []) ?collation stages = { db; collection; options; collation; stages }
let matching selector = ("$match", d selector)
let whole = [ ("allChangesForCluster", yes) ]
let in_any_case = d [ ("locale", s "en"); ("strength", i 2) ]
let required = s "required"

let open_ dbs listeners ?(more = []) { db; collection; options; collation; stages } =
  let stages = Change_stages.compile ~vars:(Query.Vars.make ?collation []) (List.map (fun stage -> d [ stage ]) stages) in
  Changes.open_ dbs listeners (Change_options.read ~db ~collection (d (more @ options))) stages

let all_kinds =
  [ ask ~collection:"a" [];
    ask ~collection:"a" [ matching [ ("fullDocument.n", i 1) ] ];
    ask ~collection:"a" [ matching [ ("fullDocument.n", d [ ("$gt", i 2) ]) ] ];
    ask ~collection:"b" [ matching [ ("documentKey._id", i 5) ] ];
    ask ~collection:"b" ~options:[ ("fullDocumentBeforeChange", s "whenAvailable") ] [ matching [ ("fullDocumentBeforeChange.n", i 2) ] ];
    ask ~collection:"b" ~options:[ ("fullDocument", s "whenAvailable"); ("showExpandedEvents", yes) ] [ matching [ ("fullDocument.n", d [ ("$in", l [ i 0; i 4 ]) ]) ] ];
    ask ~collection:"b" ~options:[ ("fullDocumentBeforeChange", required) ] [ matching [ ("operationType", s "insert") ] ];
    ask ~collection:"a" ~options:[ ("fullDocumentBeforeChange", required) ] [ matching [ ("documentKey._id", i 5); ("fullDocumentBeforeChange.n", i 2) ] ];
    ask ~collection:"c" ~options:[ ("fullDocumentBeforeChange", required) ] [ matching [ ("fullDocumentBeforeChange.n", i 2) ] ];
    ask ~options:[ ("fullDocument", required) ] [ matching [ ("fullDocument.n", i 1); ("ns.coll", s "b") ] ];
    ask ~collection:"a" [ matching [ ("fullDocument.name", s "Anna") ] ];
    ask ~collection:"a" ~collation:in_any_case [ matching [ ("fullDocument.name", s "ANNA") ] ];
    ask ~collation:in_any_case [ matching [ ("fullDocument.name", d [ ("$in", l [ s "Bert"; s "" ]) ]) ] ];
    ask ~collection:"c" [ matching [ ("operationType", s "insert") ] ];
    ask [ matching [ ("ns.coll", d [ ("$in", l [ s "a"; s "c" ]) ]) ] ];
    ask [ matching [ ("operationType", s "delete") ]; ("$project", d [ ("documentKey", i 1) ]) ];
    ask [ matching [ ("$or", l [ d [ ("updateDescription.updatedFields.n", i 3) ]; d [ ("operationType", s "drop") ] ]) ] ];
    ask [ matching [ ("$expr", d [ ("$eq", l [ s "$documentKey._id"; i 3 ]) ]) ] ];
    ask [ ("$set", d [ ("of", s "$documentKey._id") ]); matching [ ("of", i 2) ] ];
    ask ~options:[ ("showExpandedEvents", yes) ] [];
    ask ~db:"u" [ matching [ ("_id", d [ ("$exists", yes) ]); ("fullDocument.n", i 0) ] ];
    ask ~db:"admin" ~options:whole [];
    ask ~db:"admin" ~options:whole [ matching [ ("ns.db", s "u"); ("operationType", s "update") ] ] ]

(* something happens in one of two databases *)
let happen dbs =
  let pick l = List.nth l (Random.int (List.length l)) in
  let e = Databases.get dbs (pick [ "t"; "t"; "u" ]) in
  let c = Engine.collection e (pick [ "a"; "a"; "a"; "b"; "b"; "c" ]) in
  let one () = d [ ("_id", i (Random.int 8)) ] and n () = ("n", i (Random.int 5)) in
  let change ?tx u = ignore (Engine.update e ?tx c ~multi:false ~upsert:true (one ()) (d u)) in
  match Random.int 60 with
  | 0 -> Engine.drop_collection e "c"
  | 1 -> if Engine.collection_opt e "c" <> None then Engine.rename_collection e ~replace:true "c" ~into:"other"
  | 2 -> Engine.create_collection e (Engine.collection e "b") ~images:true ()
  | 3 -> Engine.together e ~alone:true (fun tx -> List.iter (fun _ -> change ~tx [ ("$set", d [ n () ]) ]) (List.init (Random.int 150) Fun.id))
  | k when k < 20 -> ignore (Engine.remove e c (one ()))
  | k when k < 40 -> change [ ("$set", d [ n () ]) ]
  | _ -> change [ n (); ("name", s (pick [ "anna"; "Anna"; "bert"; "Zoe" ])) ]

let shown event = Bson.to_string (Codec.decode event)

(* ---- what is heard, and when ---------------------------------------------------------------------------------- *)

let everything = ask ~db:"admin" ~options:whole []
let ids_of events = List.map (fun event -> Bson.to_string (get "documentKey._id" (Codec.decode event))) events
let look stream = ids_of (Changes.next stream ~docs:10 ())
let same_ids what expected got = check_eq what ~show:(String.concat ", ") ~expected:(List.map string_of_int expected) ~got

(* A bell that nobody rings would be noticed only when the time is over. *)
let hears what expected stream =
  let start = Unix.gettimeofday () in
  let some () = match look stream with [] -> None | some -> Some some in
  let rec hear n = if n <= 0 then [] else match Changes.await stream ~seconds:20. some with None -> [] | Some some -> some @ hear (n - List.length some) in
  same_ids what expected (hear (List.length expected));
  let took = Unix.gettimeofday () -. start in
  check (Printf.sprintf "%s, and at once: %.3f s" what took) (took < 10.)

let%test_unit "each hears what it would have found by itself" =
  let round (seed, durability, patience) =
    with_databases ~durability ?patience (fun dbs listeners ->
        Random.init seed;
        let begun = Bson.Timestamp { t = int_of_float (Unix.gettimeofday ()); i = 0 } in
        List.iter (fun db -> Engine.keep_log (Databases.get dbs db) (Some Burrow.Oplog.usual)) [ "t"; "u" ];
        (* some never ask before the end *)
        let later = [ ("startAtOperationTime", begun) ] in
        let streams = List.map (fun asked -> (asked, open_ dbs listeners ~more:later asked, ref [], Random.int 3)) all_kinds in
        let take docs (asked, stream, heard, _) =
          (* with what is refused all is lost that the answer had before it *)
          let docs = if List.exists (fun (_, v) -> v = required) asked.options then 1 else docs in
          if List.is_empty !heard || List.hd !heard <> "refused" then
            match Changes.next stream ~docs () with
            | events -> heard := List.rev_append (List.map shown events) !heard
            | exception Query.Refused.Refused (47, _) -> heard := "refused" :: !heard
        in
        for _ = 1 to 1000 do
          happen dbs;
          if Random.int 10 = 0 then Eio.Fiber.yield ();
          if Random.int 100 = 0 then List.iter (fun (_, engine) -> Engine.sync engine) (Databases.opened dbs);
          List.iter (fun ((_, _, _, often) as stream) -> if often > 0 && Random.int (10 * often) = 0 then take (1 + Random.int 6) stream) streams
        done;
        List.iter (fun (_, engine) -> Engine.sync engine) (Databases.opened dbs);
        let rec the_rest ((_, _, heard, _) as stream) = let before = !heard in take 1000 stream; if !heard != before then the_rest stream in
        List.iter
          (fun ((asked, stream, heard, _) as all) ->
            the_rest all;
            let alone = open_ dbs listeners ~more:later asked in
            let expected = (asked, alone, ref [], 0) in
            the_rest expected;
            let _, _, found, _ = expected in
            check_eq
              (Printf.sprintf "with %d, stream %s" seed (Bson.to_string (d asked.stages)))
              ~show:(fun events -> Printf.sprintf "%d events\n%s" (List.length events) (String.concat "\n" events))
              ~expected:(List.rev !found) ~got:(List.rev !heard);
            check "and is at an end where that is" (Changes.at_end stream = Changes.at_end alone);
            List.iter Changes.close [ stream; alone ])
          streams)
  in
  (* also if they are let go again and again *)
  List.iter round [ (1, No_sync, None); (2, No_sync, None); (3, No_sync, Some 0.001); (4, No_sync, Some 0.001); (5, Relaxed, None); (6, Relaxed, Some 0.001) ]

let%test_unit "nothing is told before the disk has it, and who only looks does not wait for that" =
  with_databases ~durability:Relaxed (fun dbs listeners ->
      let e = Databases.get dbs "t" in
      let c = Engine.collection e "c" in
      Engine.create_collection e c ();
      let stream = open_ dbs listeners (ask ~collection:"c" []) in
      let look () = List.length (Changes.next stream ~docs:10 ()) and insert id = ignore (Engine.insert e c (d [ ("_id", i id) ])) in
      let same what expected got = check_eq what ~show:string_of_int ~expected ~got in
      same "nothing has happened" 0 (look ());
      insert 1;
      same "it was written just now" 0 (look ());
      Engine.sync e;
      same "the disk has it" 1 (look ());
      insert 2;
      let heard = Changes.await stream ~seconds:10. (fun () -> match look () with 0 -> None | n -> Some n) in
      same "nobody else has to ask the disk for it" 1 (Option.value ~default:0 heard))

let%test_unit "who begins with what was written just now hears it, though nothing comes after that" =
  with_databases ~durability:Relaxed (fun dbs listeners ->
      insert dbs "t" 0;
      (* somebody reads for all, who may have found it and wait for the disk *)
      let one = open_ dbs listeners (ask ~collection:"c" []) in
      ignore (look one);
      let begin_ asked turns =
        let begun = Burrow.Clock.timestamp (Burrow.Clock.now () + 1) in
        insert dbs "t" (100 + turns);
        for _ = 1 to turns do Eio.Fiber.yield () done;
        let stream = open_ dbs listeners ~more:[ ("startAtOperationTime", begun) ] asked in
        hears (Printf.sprintf "after %d turns of the others" turns) [ 100 + turns ] stream;
        Changes.close stream;
        ignore (Engine.remove (Databases.get dbs "t") (Engine.collection (Databases.get dbs "t") "c") (d [ ("_id", i (100 + turns)) ]))
      in
      List.iter (fun asked -> List.iter (begin_ asked) (List.init 16 Fun.id)) [ ask ~collection:"c" []; ask []; everything ])

let%test_unit "one that is to begin later is there in time" =
  with_databases (fun dbs listeners ->
      insert dbs "t" 0;
      let begun = Burrow.Clock.shift (Burrow.Clock.now ()) 1. in
      let streams = List.map (open_ dbs listeners ~more:[ ("startAtOperationTime", Burrow.Clock.timestamp begun) ]) [ ask ~collection:"c" []; everything ] in
      insert dbs "t" 1;
      let write () = while Burrow.Clock.now () < begun do Eio_unix.sleep 0.01 done; insert dbs "t" 2 in
      Eio.Fiber.both (fun () -> Eio.Fiber.List.iter (hears "what is written then" [ 2 ]) streams) write)

let%test_unit "what several databases write is heard in its order, however their disks have it" =
  with_databases ~durability:Relaxed (fun dbs listeners ->
      List.iter (fun db -> insert dbs db 0) [ "t"; "u"; "v" ];
      let one = open_ dbs listeners (ask ~collection:"c" []) and all = open_ dbs listeners everything in
      same_ids "nothing yet" [] (look one @ look all);
      insert dbs "u" 1;
      insert dbs "t" 2;
      Engine.sync (Databases.get dbs "t");
      same_ids "the disk has it" [ 2 ] (look one);
      same_ids "but not what was written before it, which is waited for" [ 1; 2 ] (look all);
      let write n = insert dbs (List.nth [ "t"; "u"; "v" ] (Random.int 3)) n; if Random.bool () then Eio.Fiber.yield () in
      for round = 1 to 40 do
        let numbers = List.init (1 + Random.int 5) (fun n -> (10 * round) + n) in
        Eio.Fiber.both (fun () -> hears "each" numbers all) (fun () -> List.iter write numbers)
      done)

(* ---- databases that come ------------------------------------------------------------------------------------------ *)

(* says that it is there, and writes when its input ends *)
let write_beside dir =
  with_databases ~dir (fun dbs _ ->
      ignore (Unix.write_substring Unix.stdout "." 0 1);
      ignore (Unix.read Unix.stdin (Bytes.create 1) 0 1);
      insert dbs "t" 1;
      insert dbs "theirs" 2)

let%test_unit "it hears of a database that comes, and of what another process writes" =
  let dir = directory () in
  with_databases ~dir (fun dbs listeners ->
      Databases.keep_logs dbs ();
      insert dbs "t" 0;
      let of_ asked expected = let stream = open_ dbs listeners asked in same_ids "nothing yet" [] (look stream); (stream, expected) in
      let ours = [ of_ everything [ 1 ]; of_ (ask ~db:"ours" []) [ 1 ]; of_ (ask ~db:"ours" ~collection:"c" []) [ 1 ] ] in
      let hear streams () = Eio.Fiber.List.iter (fun (stream, expected) -> hears "what is written there" expected stream) streams in
      Eio.Fiber.both (hear ours) (fun () -> Eio_unix.sleep 0.05; insert dbs "ours" 1);
      let theirs = [ of_ everything [ 1; 2 ]; of_ (ask []) [ 1 ]; of_ (ask ~db:"theirs" ~collection:"c" []) [ 2 ] ] in
      let this = Sys.executable_name and env = Array.append (Unix.environment ()) [| "BURROW_BESIDE=" ^ dir |] in
      let its_input, input = Unix.pipe ~cloexec:true () and output, its_output = Unix.pipe ~cloexec:true () in
      let pid = Unix.create_process_env this [| this |] env its_input its_output Unix.stderr in
      List.iter Unix.close [ its_input; its_output ];
      (* to start a program can take longer than anyone listens *)
      check "the other one is there" (Eio_unix.run_in_systhread (fun () -> Unix.read output (Bytes.create 1) 0 1) = 1);
      let write () =
        Eio_unix.sleep 0.05;
        Unix.close input;
        check "the other one ended well" (Eio_unix.run_in_systhread (fun () -> snd (Unix.waitpid [] pid)) = WEXITED 0);
        Unix.close output
      in
      Eio.Fiber.both (hear theirs) write)

let%test_unit "what comes after a token is not earlier than that" =
  with_databases (fun dbs listeners ->
      let engines = List.map (Databases.get dbs) [ "t"; "u" ] in
      List.iter (fun e -> Engine.keep_log e (Some Burrow.Oplog.usual)) engines;
      (* a large one has its time for a while before it can be seen, and meanwhile others write *)
      let large = List.init 1500 (fun _ -> d [ ("text", s (String.make 1000 'x')) ]) in
      let write (e, docs, pause) over () =
        let c = Engine.collection e "c" in
        while not (Atomic.get over) do ignore (Engine.insert_many e c docs); Unix.sleepf pause done
      in
      let writers = [ (List.hd engines, [ d [] ], 0.0001); (List.nth engines 1, large, 0.03) ] in
      let follow asked =
        let stream = open_ dbs listeners asked and over = Atomic.make false and heard = ref 0 and until = Unix.gettimeofday () +. 1. in
        let writers = List.map (fun writer -> Domain.spawn (write writer over)) writers in
        let time token = (Resume_token.of_bson token).time in
        let look () =
          let until = time (Changes.token stream) in
          let is_later event = check "it is" (time (get "_id" (Codec.decode event)) >= until); incr heard in
          List.iter is_later (Changes.next stream ~docs:1000 ());
          Eio.Fiber.yield ()
        in
        let finally () = Atomic.set over true; Eio_unix.run_in_systhread (fun () -> List.iter Domain.join writers) in
        Fun.protect ~finally (fun () -> while Unix.gettimeofday () < until do look () done);
        check "there was something" (!heard > 0);
        Changes.close stream
      in
      List.iter follow [ everything; ask ~db:"admin" ~options:whole [ matching [ ("ns.db", s "u") ] ]; ask ~db:"u" [] ])

(* The disk has the gap already, and not yet what comes behind it, when the one who reads for all finds both. *)
let%test_unit "who listens while the log is put away and begun again hears that something is missing" =
  with_databases ~durability:Relaxed (fun dbs listeners ->
      let e = Databases.get dbs "t" in
      let c = Engine.collection e "c" in
      let insert id = ignore (Engine.insert e c (d [ ("_id", i id) ])) in
      insert 0;
      let stream = open_ dbs listeners (ask ~collection:"c" []) in
      ignore (Changes.next stream ~docs:10 ());
      Engine.keep_log e None;
      insert 1;
      Engine.keep_log e (Some Burrow.Oplog.usual);
      Domain.join (Domain.spawn (fun () -> Engine.sync e)); (* and no other fiber of this one has had a turn *)
      insert 2;
      for _ = 1 to 10 do Eio.Fiber.yield () done;
      refused 136 (fun () -> ignore (Changes.next stream ~docs:10 ()); Engine.sync e; ignore (Changes.next stream ~docs:10 ())))

let%test_unit "only those wake up that something is for" =
  with_databases (fun dbs listeners ->
      let e = Databases.get dbs "t" in
      let c = Engine.collection e "c" and other = Engine.collection e "other" in
      List.iter (fun c -> Engine.create_collection e c ()) [ c; other ];
      let streams = List.init 100 (fun room -> (open_ dbs listeners (ask ~collection:"c" [ matching [ ("fullDocument.room", i room) ] ]), ref 0)) in
      let looks () = List.fold_left (fun n (_, looks) -> n + !looks) 0 streams in
      let hear (stream, looks) () =
        let look () = incr looks; match Changes.next stream ~docs:10 () with [] -> None | some -> Some some in
        ignore (Changes.await stream ~seconds:0.3 look)
      in
      let write () =
        Eio_unix.sleep 0.05;
        check_eq "all wait" ~show:string_of_int ~expected:100 ~got:(looks ());
        for n = 1 to 50 do ignore (Engine.insert e c (d [ ("_id", i n); ("room", i 7) ])); Eio.Fiber.yield () done;
        ignore (Engine.insert e other (d [ ("room", i 8) ]))
      in
      List.iter (fun (stream, _) -> ignore (Changes.next stream ~docs:10 ())) streams;
      Eio.Fiber.all (write :: List.map hear streams);
      (* and each once more when its time is over *)
      check (Printf.sprintf "%d looks" (looks ())) (looks () < 210))

let%test_unit "who has been away for long is not told any more, and misses nothing if he comes" =
  with_databases ~patience:0.05 (fun dbs listeners ->
      insert dbs "t" 0;
      let away = open_ dbs listeners (ask ~collection:"c" []) and all = open_ dbs listeners everything in
      let waits = open_ dbs listeners (ask ~collection:"c" [ matching [ ("documentKey._id", i 3) ] ]) in
      List.iter (fun stream -> same_ids "nothing yet" [] (look stream)) [ away; all; waits ];
      let come () =
        insert dbs "t" 1;
        while Listeners.listening listeners > 1 do Eio_unix.sleep 0.01 done;
        insert dbs "t" 2;
        same_ids "what was written before and after that" [ 1; 2 ] (look away);
        check "and he is told again" (Listeners.listening listeners > 1);
        same_ids "in all databases, too" [ 1; 2 ] (look all);
        insert dbs "t" 3
      in
      Eio.Fiber.both come (fun () -> hears "who waits is there all the time" [ 3 ] waits);
      hears "once" [ 3 ] away;
      List.iter Changes.close [ away; all; waits ];
      check_eq "nobody is left" ~show:string_of_int ~expected:0 ~got:(Listeners.listening listeners))

let () = match Sys.getenv_opt "BURROW_BESIDE" with Some dir -> write_beside dir | None -> exit (run ())
