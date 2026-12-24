(* In whose name one fiber does what others have asked for. *)

open Support

exception Over

(* so many turns that it is asked in between *)
let long = d [ ("$reduce", d [ ("input", d [ ("$range", l [ i 0; i 5000 ]) ]); ("initialValue", i 0); ("in", d [ ("$add", l [ s "$$value"; s "$_id" ]) ]) ]) ]
let slow = d [ ("$expr", d [ ("$gt", l [ long; i 0 ]) ]) ]
let over () = raise Over

(* It is asked at one step in so many, whoever has taken those before it. From here on there are as many as can be until then, and a small write has far fewer. *)
let after_a_turn () =
  let asked = ref false in
  Turns.taking (fun () -> asked := true) (fun () -> while not !asked do Query.Pace.step () done)

let%test_unit "what takes long in one document is asked whether it is to go on" =
  with_docs [ d [ ("_id", i 1) ] ] (fun db c ->
      let n = ref 0 in
      check_ids "all of it" [ "1" ] (Turns.taking (fun () -> incr n) (fun () -> Engine.find db c slow));
      check (Printf.sprintf "asked %d times" !n) (!n > 10);
      check_raises "it ends" (fun e -> e = Over) (fun () -> Turns.taking over (fun () -> Engine.find db c slow));
      check_raises "a write ends" (fun e -> e = Over) (fun () ->
          Turns.taking over (fun () -> Engine.update db c ~multi:false ~upsert:false all (l [ d [ ("$set", d [ ("v", long) ]) ] ])));
      check_docs "and wrote nothing" [ d [ ("_id", i 1) ] ] (Engine.find db c all);
      check_ids "nobody is asked outside of it" [ "1" ] (Engine.find db c slow))

let%test_unit "an observer hears of a write, however little time is left to who wrote" =
  with_docs [ d [ ("_id", i 1) ] ] (fun db c ->
      let heard = ref [] in
      let note id _ = heard := id :: !heard in
      let stop = Engine.observe db c (Backend.query ~selector:slow ()) (Observer.by_fields ~added:note ~changed:(fun _ _ _ -> ()) ~removed:ignore) in
      after_a_turn ();
      Turns.taking over (fun () ->
          ignore (Engine.insert db c (d [ ("_id", i 2) ]));
          let tx = Engine.begin_txn db in
          ignore (Engine.insert db ~tx c (d [ ("_id", i 3) ]));
          Engine.commit_txn db tx);
      let heard_all = Eio.Promise.create () in
      Engine.fence c (Eio.Promise.resolve (snd heard_all));
      Eio.Promise.await (fst heard_all);
      stop ();
      check_eq "all three" ~show:string_of_int ~expected:3 ~got:(List.length !heard))

let%test_unit "of several writes that are done together each has its own time" =
  with_docs (List.init 3 (fun k -> d [ ("_id", i (k + 1)) ])) (fun db c ->
      let update id = (Engine.update db c ~multi:false ~upsert:false (d [ ("_id", i id) ]) (l [ d [ ("$set", d [ ("v", long) ]) ] ])).modified in
      let asked = ref 0 and ended = ref false in
      let tx = Engine.begin_txn db in
      Eio.Fiber.all
        [ (fun () -> match Turns.taking over (fun () -> update 1) with _ -> () | exception Over -> ended := true);
          (fun () -> ignore (update 2));
          (fun () -> ignore (Turns.taking (fun () -> incr asked) (fun () -> update 3)));
          (fun () -> Eio.Fiber.yield (); Engine.abort_txn db tx) ];
      check "the first one ended" !ended;
      check "the third one was asked" (!asked > 10);
      check_ids "the others are there" [ "2"; "3" ] (Engine.find db c (d [ ("v", d [ ("$exists", Bson.bool true) ]) ])))
