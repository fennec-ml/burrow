(* Commands that are small and would take for ever: others go on meanwhile, they end when they should, and none takes all of the memory. *)

open Support

let range n = d [ ("$range", l [ i 0; i n ]) ]
let sum_of input inside = d [ ("$reduce", d [ ("input", input); ("initialValue", i 0); ("in", d [ ("$add", l [ s "$$value"; inside ]) ]) ]) ]

(* ten milliards of turns *)
let endless = sum_of (range 100_000) (sum_of (range 100_000) (s "$$this"))

(* of one document that has the text of 'a's *)
let of_one e = [ ("aggregate", s "one"); ("pipeline", l [ d [ ("$project", d [ ("v", e) ]) ] ]); ("cursor", d []) ]
let with_one f = with_client (fun server run -> ignore (run [ ("insert", s "one"); ("documents", l [ d [ ("_id", i 1); ("a", s (String.make 60 'a')) ] ]) ]); f server run)
let within ms command = command @ [ ("maxTimeMS", i ms) ]

(* how often another fiber had its turn while this was done *)
let turns (server : server) f =
  let over = ref false and turns = ref 0 in
  Eio.Fiber.both (fun () -> Fun.protect f ~finally:(fun () -> over := true)) (fun () -> while not !over do Eio.Time.sleep (Eio.Stdenv.clock server.env) 0.001; incr turns done);
  !turns

let%test_unit "others go on while one document takes long, and maxTimeMS ends it" =
  with_one (fun server run ->
      let pattern = d [ ("$regexMatch", d [ ("input", d [ ("$concat", l (List.init 200 (fun _ -> s "$a"))) ]); ("regex", s "(.*)*(.*)*(.*)*b\\1") ]) ] in
      let set = d [ ("q", d []); ("u", l [ d [ ("$set", d [ ("v", endless) ]) ] ]) ] in
      List.iter
        (fun (what, command) ->
          (* a pattern has a patience of its own, which a fast machine is through with first *)
          let ends = function Query.Refused.Refused ((50 | 51156), _) -> true | _ -> false in
          let had = turns server (fun () -> check_raises (what ^ " ends") ends (fun () -> run (within 400 command))) in
          check (Printf.sprintf "%s: others had only %d turns" what had) (had > 3))
        [ ("an expression", of_one endless); ("one that is constant", of_one (sum_of (d [ ("$literal", l [ i 1 ]) ]) endless));
          ("a pattern", of_one pattern); ("a selector", [ ("find", s "one"); ("filter", d [ ("$expr", endless) ]) ]);
          ("a map", of_one (d [ ("$size", d [ ("$map", d [ ("input", range 100_000); ("in", endless) ]) ]) ])) ];
      refused 50 (fun () -> run (within 400 [ ("update", s "one"); ("updates", l [ set ]) ]));
      is "nothing was written" "cursor.firstBatch.0.v" Null (run [ ("find", s "one") ]))

(* [f] is given another client, and a calculation that takes long, for OCaml looks at each of the documents *)
let with_many f =
  with_client (fun server run ->
      let documents k = l (List.init 10_000 (fun n -> d [ ("_id", i ((10_000 * k) + n)); ("n", i (n mod 100)) ])) in
      for k = 0 to 4 do ignore (run [ ("insert", s "many"); ("documents", documents k) ]) done;
      let slow = d [ ("$match", d [ ("$expr", d [ ("$eq", l [ sum_of (range 20) (s "$n"); d [ ("$multiply", l [ i 20; s "$n" ]) ] ]) ]) ]) ] in
      let command = [ ("aggregate", s "many"); ("pipeline", l [ slow; d [ ("$count", s "n") ] ]); ("cursor", d []) ] in
      let calculate () = is "all of them" "cursor.firstBatch" (l [ d [ ("n", i 50_000) ] ]) (run (within 60_000 command)) in
      f (Client.run (server.connect ())) calculate)

let%test_unit "it ends, however often others make and drop collections" =
  with_many (fun other calculate ->
      let over = ref false and dropped = ref 0 and most = 400 in
      let make_and_drop () =
        while not !over && !dropped < most do
          ignore (other ~db:"t" [ ("insert", s "another"); ("documents", l [ d [] ]) ]);
          ignore (other ~db:"t" [ ("drop", s "another") ]);
          incr dropped
        done
      in
      Eio.Fiber.both make_and_drop (fun () -> calculate (); over := true);
      check "it did not wait for the last one" (!dropped < most))

let%test_unit "it has all that was there, also if its collection is dropped meanwhile" =
  with_many (fun other calculate ->
      let is_begun () = get "inprog.0.opid" (other ~db:"admin" [ ("currentOp", i 1); ("command.aggregate", s "many") ]) <> Null in
      Eio.Fiber.both calculate (fun () -> wait_until "it to begin" is_begun; ignore (other ~db:"t" [ ("drop", s "many") ])))

let%test_unit "whose time is over as it is answered is answered all the same" =
  let running = Running.start () in
  Running.limit running 0.;
  refused 50 (fun () -> Running.work running (fun () -> Running.check running));
  Running.check running;
  with_one (fun _ run ->
      let rows = d [ ("$map", d [ ("input", range 3000); ("in", d [ ("a", d [ ("b", l [ s "$$this" ]) ]) ]) ]) ] in
      let ok = ref 0 and late = ref 0 in
      for k = 1 to 300 do
        match run (within (1 + (k mod 30)) (of_one rows)) with _ -> incr ok | exception Query.Refused.Refused (50, _) -> incr late
      done;
      check (Printf.sprintf "%d in time and %d not" !ok !late) (!ok + !late = 300))

let%test_unit "it can be killed, and a writer after it is none the worse" =
  with_one (fun server run ->
      let update = [ ("update", s "one"); ("updates", l [ d [ ("q", d []); ("u", l [ d [ ("$set", d [ ("v", endless) ]) ] ]) ] ]) ] in
      let other = server.connect () and third = server.connect () in
      let rec kill () =
        let mine = Client.run other ~db:"admin" [ ("currentOp", i 1); ("command.update", s "one") ] in
        match get "inprog.0.opid" mine with
        | Null -> Eio.Fiber.yield (); kill ()
        | id -> ignore (Client.run other ~db:"admin" [ ("killOp", i 1); ("op", id) ])
      in
      Eio.Fiber.all
        [ (fun () -> refused 11601 (fun () -> run update));
          (fun () -> is "one that waited for the writer" "n" (i 1) (Client.run third ~db:"t" (within 60_000 [ ("insert", s "one"); ("documents", l [ d [ ("_id", i 2) ] ]) ])));
          kill ])

let%test_unit "what ends for two reasons in the same moment has one error" =
  Eio_main.run @@ fun _ ->
  let killed = Running.start () and bell, ring = Eio.Promise.create () in
  let wait () = Running.waiting killed (fun () -> Eio.Promise.await bell; Running.check killed) in
  refused 237 (fun () -> Eio.Fiber.both wait (fun () -> Eio.Promise.resolve ring (); Running.end_ killed 237 "away"));
  let late = Running.start () in
  Running.limit late 0.01;
  refused 50 (fun () -> Running.in_turn late (fun come -> (try Eio.Fiber.await_cancel () with Eio.Cancel.Cancelled _ -> ()); come ()))

let%test_unit "a value that doubles is refused before it is large" =
  with_one (fun _ run ->
      let doubled first inside = of_one (d [ ("$reduce", d [ ("input", range 60); ("initialValue", first); ("in", inside) ]) ]) in
      let twice = l [ s "$$value"; s "$$value" ] in
      refused 10334 (fun () -> run (doubled (s "x") (d [ ("$concat", twice) ])));
      refused 10334 (fun () -> run (doubled (s "x") (d [ ("$replaceAll", d [ ("input", s "$$value"); ("find", s "x"); ("replacement", s "xx") ]) ])));
      refused 146 (fun () -> run (doubled (l [ i 1 ]) (d [ ("$concatArrays", twice) ])));
      refused 146 (fun () -> run (doubled (d []) (d [ ("a", s "$$value"); ("b", s "$$value") ])));
      refused 146 (fun () -> run (of_one (d [ ("$size", range 2_000_000_000) ]))))

let%test_unit "a command makes the memory grow by so much and no more" =
  with_server ~max_command_memory:30_000_000 (fun server ->
      let run = Client.run (server.connect ()) ~db:"t" in
      let unwound name = [ d [ ("$set", d [ (name, range 1000) ]) ]; d [ ("$unwind", s ("$" ^ name)) ] ] in
      let all = d [ ("$group", d [ ("_id", Null); ("all", d [ ("$push", d [ ("x", s "$x"); ("y", s "$y"); ("z", s "$z") ]) ]) ]) ] in
      let command = [ ("aggregate", i 1); ("pipeline", l ((d [ ("$documents", l [ d [] ]) ] :: List.concat_map unwound [ "x"; "y"; "z" ]) @ [ all ])); ("cursor", d []) ] in
      refused 146 (fun () -> run command);
      is "the next one" "ok" (Float 1.) (run [ ("ping", i 1) ]))

(* The more there is already, the longer it takes until OCaml looks how large its heap is, and what is large is not allocated where that would be seen. *)
let%test_unit "large values count as soon as they are there" =
  let others = Bytes.create 300_000_000 in
  with_server ~max_command_memory:30_000_000 (fun server ->
      let run = Client.run (server.connect ()) ~db:"t" in
      ignore (run [ ("insert", s "c"); ("documents", l [ d [ ("_id", i 0); ("t", s (String.make 60_000 't')); ("l", l (List.init 10_000 i)) ] ]) ]);
      let unwind = d [ ("$unwind", s "$l") ] and longer = d [ ("$concat", l [ s "$t"; s "x" ]) ] in
      let each = d [ ("$map", d [ ("input", s "$l"); ("in", longer) ]) ] in
      let made () = let minor, promoted, major = Gc.counters () in (minor +. major -. promoted) /. 131072. in
      let stopped (what, stages) =
        let before = made () in
        refused 146 (fun () -> run [ ("aggregate", s "c"); ("pipeline", l stages); ("cursor", d []) ]);
        check (Printf.sprintf "%s: %.0f MB were made of 600" what (made () -. before)) (made () -. before < 150.)
      in
      List.iter stopped
        [ ("written for the client", [ unwind; d [ ("$sort", d [ ("l", i (-1)) ]) ] ]);
          ("pushed", [ unwind; d [ ("$group", d [ ("_id", Null); ("all", d [ ("$push", longer) ]) ]) ]; d [ ("$count", s "n") ] ]);
          ("in an expression", [ d [ ("$project", d [ ("n", d [ ("$size", each) ]) ]) ] ]) ];
      ignore (Sys.opaque_identity others))

let%test_unit "what a question has left is collected when nobody asks any more" =
  with_server (fun server ->
      let run = Client.run (server.connect ()) ~db:"t" in
      let heap () = (Gc.quick_stat ()).heap_words * 8 / 1024 / 1024 in
      ignore (run [ ("insert", s "c"); ("documents", l [ d [ ("_id", i 0); ("t", s (String.make 60_000 't')); ("l", l (List.init 5000 i)) ] ]) ]);
      Gc.full_major ();
      let before = heap () in
      let all = [ d [ ("$unwind", s "$l") ]; d [ ("$sort", d [ ("l", i (-1)) ]) ] ] in
      let first = run [ ("aggregate", s "c"); ("pipeline", l all); ("cursor", d [ ("batchSize", i 1) ]) ] in
      Gc.minor ();
      check (Printf.sprintf "%d MB beside %d" (heap ()) before) (heap () > before + 200);
      ignore (run [ ("killCursors", s "c"); ("cursors", l [ get "cursor.id" first ]) ]);
      (* as every driver does, which only waits to hear of something *)
      let hears = server.connect () in
      let version = get "topologyVersion" (Client.run hears ~db:"admin" [ ("hello", i 1) ]) in
      let listen () = ignore (Client.run hears ~db:"admin" [ ("hello", i 1); ("topologyVersion", version); ("maxAwaitTimeMS", i 60_000) ]) in
      Eio.Fiber.first listen (fun () -> wait_until "it to be collected" (fun () -> heap () < before + 20)))

(* to sort and to group is done in C, with memory that OCaml's collector knows nothing of *)
let%test_unit "what a query holds outside of OCaml's heap counts, too" =
  with_server ~max_command_memory:4_000_000 (fun server ->
      let run = Client.run (server.connect ()) ~db:"t" in
      let documents k = List.init 10_000 (fun n -> d [ ("_id", i ((10_000 * k) + n)); ("text", s (Printf.sprintf "%040d" (((10_000 * k) + n) * 7919 mod 100_003))) ]) in
      let insert k = run [ ("insert", s "many"); ("documents", l (documents k)) ] in
      for k = 0 to 9 do is "inserted" "n" (i 10_000) (insert k) done;
      let first pipeline = [ ("aggregate", s "many"); ("pipeline", l (pipeline @ [ d [ ("$limit", i 1) ] ])); ("cursor", d []) ] in
      let group field = d [ ("$group", d [ ("_id", field); ("n", d [ ("$sum", i 1) ]) ]) ] in
      List.iter
        (fun (what, command) -> check_raises what (function Query.Refused.Refused (146, _) -> true | _ -> false) (fun () -> run command))
        [ ("a group", first [ group (s "$text") ]); ("a sort", [ ("find", s "many"); ("sort", d [ ("text", i 1); ("_id", i 1) ]) ]);
          ("a distinct", [ ("distinct", s "many"); ("key", s "text") ]) ];
      is "what holds little" "cursor.firstBatch.0.n" (i 100_000) (run (first [ group Null ])))

(* The clock is looked at after some steps only, and several threads can collect very much in them. *)
let%test_unit "what is held outside of the heap is noticed at the next step" =
  with_server (fun server ->
      let e = Burrow.Databases.get server.databases "t" in
      let c = Burrow.Engine.collection e "many" in
      ignore (Burrow.Engine.insert_many e c (List.init 20_000 (fun n -> d [ ("_id", i n); ("text", s (Printf.sprintf "%0100d" (n * 7919 mod 20_011))) ])));
      for k = 1 to 20 do
        let most = 100_000 * k in
        let running = Running.start ~memory:most () and before = Burrow.Store.held () and steps = ref 0 in
        let pace () = if Burrow.Store.held () - before > most then incr steps; Running.step running in
        refused 146 (fun () -> Burrow.Engine.find e ~pace ~sort:(d [ ("text", i 1) ]) c (d []));
        check_eq (Printf.sprintf "steps with more than %d bytes" most) ~show:string_of_int ~expected:1 ~got:!steps
      done)

(* One sorts, and stops in the middle of it. Two others go on then: one has waited for that, and one has not, so that all of it seems to be its own. *)
let%test_unit "and what others hold while one waits is theirs" =
  with_server (fun server ->
      let e = Burrow.Databases.get server.databases "t" and most = 1_000_000 in
      let c = Burrow.Engine.collection e "many" in
      ignore (Burrow.Engine.insert_many e c (List.init 20_000 (fun n -> d [ ("_id", i n); ("text", s (Printf.sprintf "%0100d" (n * 7919 mod 20_011))) ])));
      let much, tell = Eio.Promise.create () and over, end_ = Eio.Promise.create () in
      let sort () =
        let before = Burrow.Store.held () in
        let pace () = if Burrow.Store.held () - before > 2 * most && Eio.Promise.try_resolve tell () then Eio.Promise.await over in
        check "it has held so much" (List.length (Burrow.Engine.find e ~pace ~sort:(d [ ("text", i 1) ]) c (d [])) = 20_000 && Eio.Promise.is_resolved much)
      in
      let look () =
        let waited = Running.start ~memory:most () and not_ = Running.start ~memory:most () in
        Running.waiting waited (fun () -> Eio.Promise.await much);
        Running.look waited;
        refused 146 (fun () -> Running.look not_);
        Eio.Promise.resolve end_ ()
      in
      Eio.Fiber.both look sort)

(* Each domain counts for itself what is held in it. *)
let%test_unit "a server that has worked elsewhere a hundred times refuses no more than a new one" =
  with_server ~max_command_memory:50_000_000 (fun server ->
      let run = Client.run (server.connect ()) ~db:"t" in
      let documents k = List.init 5000 (fun n -> d [ ("_id", i ((5000 * k) + n)); ("text", s (string_of_int (((5000 * k) + n) * 7919 mod 20_011))) ]) in
      for k = 0 to 3 do is "inserted" "n" (i 5000) (run [ ("insert", s "many"); ("documents", l (documents k)) ]) done;
      Burrow.Elsewhere.use 1;
      Fun.protect ~finally:(fun () -> Burrow.Elsewhere.use 0) @@ fun () ->
      let grouped = [ d [ ("$group", d [ ("_id", s "$text"); ("n", d [ ("$sum", i 1) ]) ]) ]; d [ ("$count", s "n") ] ] in
      for k = 1 to 100 do
        is (Printf.sprintf "group %d" k) "cursor.firstBatch.0.n" (i 20_000) (run [ ("aggregate", s "many"); ("pipeline", l grouped); ("cursor", d []) ]);
        if k mod 10 = 0 then
          match run [ ("distinct", s "many"); ("key", s "text") ] with
          | Document (("values", Array all) :: _) when List.length all = 20_000 -> ()
          | _ -> fail (Printf.sprintf "a distinct behind %d groups" k)
      done)

let%test_unit "what is wide takes no longer for each of its fields" =
  with_client (fun _ run ->
      let n = 20_000 in
      let fields v = List.init n (fun k -> (Printf.sprintf "f%d" k, v k)) in
      ignore (run [ ("insert", s "wide"); ("documents", l [ d (("_id", i 1) :: fields i) ]) ]);
      let update what u = is what "nModified" (i 1) (run (within 20_000 [ ("update", s "wide"); ("updates", l [ d [ ("q", d []); ("u", u) ] ]) ])) in
      let first what name expected command = is what ("cursor.firstBatch.0." ^ name) expected (run (within 20_000 command)) in
      update "$inc" (d [ ("$inc", d (fields (fun _ -> i 1))) ]);
      first "all were counted" "f19999" (i 20_000) [ ("find", s "wide") ];
      first "a projection" "f19999" (i 20_000) [ ("find", s "wide"); ("projection", d (fields (fun _ -> i 1))) ];
      first "one that leaves out" "f19999" Null [ ("find", s "wide"); ("projection", d (fields (fun _ -> i 0))) ];
      update "$unset" (d [ ("$unset", d (fields (fun _ -> i 1))) ]);
      first "nothing is left" "f19999" Null [ ("find", s "wide") ];
      let values = l (List.init n i) in
      update "$addToSet" (d [ ("$addToSet", d [ ("l", d [ ("$each", values) ]) ]) ]);
      first "all of many" "_id" (i 1) [ ("find", s "wide"); ("filter", d [ ("l", d [ ("$all", l (List.init 300 (fun k -> i (n - 1 - k)))) ]) ]); ("projection", d [ ("_id", i 1) ]) ];
      update "$pullAll" (d [ ("$pullAll", d [ ("l", values) ]) ]);
      first "an empty array" "l" (l []) [ ("find", s "wide") ])

(* a mark of the clock at each 16th, and then as it takes: at each one here *)
let%test_unit "a loop asks as often as its turns are long" =
  Eio_main.run @@ fun _ ->
  let running = Running.start () and looks = ref 0 in
  Burrow.Turns.taking (fun () -> incr looks; Running.look running) (fun () -> for k = 0 to 99 do Unix.sleepf 0.001; Query.Pace.at k done);
  check (Printf.sprintf "%d times" !looks) (!looks > 50)

(* {ping: 1, comment: {"": null, "": null, ...}}, where two bytes become six words *)
let of_nulls n =
  let nulls = "\003comment\000" ^ int32 (5 + (2 * n)) ^ String.concat "" (List.init n (fun _ -> "\010\000")) ^ "\000" in
  let fields = "\016ping\000" ^ int32 1 ^ nulls ^ "\002$db\000" ^ int32 2 ^ "t\000" in
  let body = int32 0 ^ "\000" ^ int32 (5 + String.length fields) ^ fields ^ "\000" in
  int32 (16 + String.length body) ^ int32 7 ^ int32 0 ^ int32 2013 ^ body

let%test_unit "others go on while a long message is read, and it takes no more memory than a command" =
  let answered ?max_command_memory n =
    (* what counts is how much the heap grows *)
    Gc.compact ();
    with_server ?max_command_memory (fun server ->
        let client = socket server and answer = ref "" and long = of_nulls n in
        let had = turns server (fun () -> client.write long; answer := message client) in
        let first = Result.get_ok (Frame.parse !answer).command in
        client.write (of_nulls 1);
        is "the next one" "ok" (i 1) (Result.get_ok (Frame.parse (message client)).command);
        (first, had))
  in
  let answer, had = answered 1_500_000 in
  is "read" "ok" (i 1) answer;
  check (Printf.sprintf "others had only %d turns" had) (had > 3);
  let answer, _ = answered ~max_command_memory:30_000_000 1_500_000 in
  is "too large" "code" (i 146) answer

(* 3,000 documents that all have the same value, so that a join of three has 27 milliards *)
let with_alike f =
  with_client (fun server run ->
      let doc n = d [ ("_id", i n); ("k", i 1); ("next", i ((n + 1) mod 3000)); ("t", s (String.make 8000 't')) ] in
      ignore (run [ ("insert", s "c"); ("documents", l (List.init 3000 doc)) ]);
      f server run)

let joined ?(more = []) as_ = d [ ("$lookup", d ([ ("from", s "c"); ("localField", s "k"); ("foreignField", s "k"); ("as", s as_) ] @ more)) ]
let nothing_long = ("pipeline", l [ d [ ("$project", d [ ("k", i 1) ]) ] ])
let count = d [ ("$count", s "n") ]
let of_all stages = [ ("aggregate", s "c"); ("pipeline", l stages); ("cursor", d []) ]

let%test_unit "a join that would take for ever ends when it should" =
  with_alike (fun server run ->
      let short = joined ~more:[ nothing_long ] in
      let compared = d [ ("$expr", d [ ("$lt", l [ d [ ("$add", l [ s "$k"; s "$$k" ]) ]; i 5 ]) ]) ] in
      let by_condition = d [ ("$lookup", d [ ("from", s "c"); ("let", d [ ("k", s "$k") ]); ("pipeline", l [ d [ ("$match", compared) ] ]); ("as", s "x") ]) ] in
      let way = d [ ("from", s "c"); ("startWith", s "$_id"); ("connectFromField", s "next"); ("connectToField", s "_id"); ("as", s "x") ] in
      let endless =
        [ ("one in another", [ short "x"; d [ ("$unwind", s "$x") ]; short "y"; d [ ("$unwind", s "$y") ]; short "z"; d [ ("$unwind", s "$z") ]; count ]);
          ("by a condition", [ by_condition; d [ ("$unwind", s "$x") ]; by_condition; count ]); ("a way through all, from each", [ d [ ("$graphLookup", way) ]; count ]) ]
      in
      List.iter
        (fun (what, stages) ->
          let had = turns server (fun () -> refused 50 (fun () -> run (within 300 (of_all stages)))) in
          check (Printf.sprintf "%s: others had only %d turns" what had) (had > 3);
          let other = server.connect () in
          let rec kill () =
            match get "inprog.0.opid" (Client.run other ~db:"admin" [ ("currentOp", i 1); ("command.aggregate", s "c") ]) with
            | Null -> Eio.Fiber.yield (); kill ()
            | id -> ignore (Client.run other ~db:"admin" [ ("killOp", i 1); ("op", id) ])
          in
          Eio.Fiber.both (fun () -> refused 11601 (fun () -> run (of_all stages))) kill)
        endless)

let%test_unit "a join that finds more than a document can have" =
  with_alike (fun _ run ->
      let long = joined "x" in
      let one = d [ ("$limit", i 1) ] in
      let is_n what n stages = is what "cursor.firstBatch.0.n" (i n) (run (of_all stages)) in
      is_n "taken apart" 3000 [ one; long; d [ ("$unwind", s "$x") ]; count ];
      is_n "counted" 3000 [ one; long; d [ ("$project", d [ ("n", d [ ("$size", s "$x") ]) ]) ] ];
      refused 10334 (fun () -> run (of_all [ one; long ])))
