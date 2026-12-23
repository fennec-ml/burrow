(* What observers hear of the engine's writes. What a change means for a query is tested with the collections in memory. *)
open Support

let doc n more = d (("_id", i n) :: more)

let observe ?sort ?limit ?fields ?(selector = all) db c =
  let heard = ref [] in
  let hear fmt = Printf.ksprintf (fun e -> heard := e :: !heard) fmt in
  let stop =
    Engine.observe db c
      (Backend.query ~selector ?sort ?limit ?fields ())
      (Observer.by_fields
         ~added:(fun id f -> hear "+%s %s" id (Bson.to_string f))
         ~changed:(fun id f cleared -> hear "~%s %s -%s" id (Bson.to_string f) (String.concat "," cleared))
         ~removed:(fun id -> hear "-%s" id))
  in
  ((fun () -> let l = List.rev !heard in heard := []; l), stop)

let is what expected got = check_eq what ~show:(String.concat " | ") ~expected ~got

let%test_unit "one query" =
  with_docs [ doc 1 [ ("on", i 1); ("n", i 1) ]; doc 2 [ ("on", i 0) ] ] (fun db c ->
      let update n change = ignore (Engine.update db c ~multi:false ~upsert:false (d [ ("_id", i n) ]) change) in
      let heard, stop = observe db c ~selector:(d [ ("on", i 1) ]) ~fields:(d [ ("on", i 0) ]) in
      is "to begin with" [ "+1 {n: 1}" ] (heard ());
      ignore (Engine.insert db c (doc 3 [ ("on", i 1) ]));
      ignore (Engine.insert db c (doc 4 [ ("on", i 0) ]));
      update 1 (set [ ("n", i 2) ]);
      update 1 (d [ ("$unset", d [ ("n", i 1) ]) ]);
      update 2 (set [ ("on", i 1) ]);
      update 3 (set [ ("on", i 0) ]);
      ignore (Engine.remove db c (d [ ("_id", i 2) ]));
      is "each in its turn" [ "+3 {}"; "~1 {n: 2} -"; "~1 {} -n"; "+2 {}"; "-3"; "-2" ] (heard ());
      Engine.drop_collection db "t";
      is "dropped" [ "-1" ] (heard ());
      ignore (Engine.insert db c (doc 5 [ ("on", i 1) ]));
      is "and new" [ "+5 {}" ] (heard ());
      stop ();
      ignore (Engine.insert db c (doc 6 [ ("on", i 1) ]));
      is "no more" [] (heard ()))

let%test_unit "a window" =
  with_docs (List.init 5 (fun n -> doc n [ ("n", i n) ])) (fun db c ->
      index db c [ ("n", up) ];
      let heard, _ = observe db c ~sort:(d [ ("n", down) ]) ~limit:2 in
      is "the last two" [ "+4 {n: 4}"; "+3 {n: 3}" ] (heard ());
      ignore (Engine.insert db c (doc 9 [ ("n", i 9) ]));
      is "one pushes out another" [ "-3"; "+9 {n: 9}" ] (heard ());
      ignore (Engine.remove db c (d [ ("n", d [ ("$gte", i 4) ]) ]));
      is "and others come up" [ "+2 {n: 2}"; "+3 {n: 3}" ] (List.sort compare (List.filter (fun e -> e.[0] = '+') (heard ()))))

let%test_unit "a session is heard of when it is committed" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      let heard, _ = observe db c in
      let tx = Engine.begin_txn db in
      ignore (Engine.insert db ~tx c (doc 1 []));
      is "not yet" [] (heard ());
      Engine.commit_txn db tx;
      is "now" [ "+1 {}" ] (heard ());
      let tx = Engine.begin_txn db in
      ignore (Engine.remove db ~tx c all);
      Engine.abort_txn db tx;
      is "never" [] (heard ()))

let%test_unit "an observer may write" =
  with_db (fun db ->
      let c = Engine.collection db "t" and log = Engine.collection db "log" in
      let stop =
        Engine.observe db c (Backend.query ())
          (Observer.by_fields ~changed:(fun _ _ _ -> ()) ~removed:ignore ~added:(fun id _ ->
               ignore (Engine.insert db log (d [ ("of", s id) ]));
               if id = "1" then ignore (Engine.insert db c (doc 2 []))))
      in
      ignore (Engine.insert db c (doc 1 []));
      let heard, wait = Eio.Promise.create () in
      Engine.fence c (Eio.Promise.resolve wait);
      Eio.Promise.await heard;
      check "both are logged" (Engine.count db log all = 2);
      stop ())

let%test_unit "one that begins while others write misses nothing and hears nothing twice" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      let counts = Array.init 20 (fun _ -> Hashtbl.create 64) in
      let writer f () = for n = 0 to 99 do ignore (Engine.insert db c (doc ((1000 * f) + n) [])) done in
      let observer k () =
        for _ = 0 to k do Eio.Fiber.yield () done;
        let added id _ = Hashtbl.replace counts.(k) id (1 + Option.value ~default:0 (Hashtbl.find_opt counts.(k) id)) in
        ignore (Engine.observe db c (Backend.query ()) (Observer.by_fields ~added ~changed:(fun _ _ _ -> ()) ~removed:ignore) : unit -> unit)
      in
      Eio.Fiber.all (List.init 5 writer @ List.init 20 observer);
      let heard, wait = Eio.Promise.create () in
      Engine.fence c (Eio.Promise.resolve wait);
      Eio.Promise.await heard;
      Array.iter (fun t -> check "each once" (Hashtbl.length t = 500 && Hashtbl.fold (fun _ n ok -> ok && n = 1) t true)) counts)

let () = exit (run ())
