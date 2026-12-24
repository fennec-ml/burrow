open Support

let away ~from = Domain.self () <> from

(* only somebody in another processor can let this end *)
let until flag = while not (Atomic.get flag) do Domain.cpu_relax () done

let%test_unit "a long read goes on elsewhere, and others go on here" =
  with_db (fun e ->
      let c = Engine.collection e "c" in
      ignore (Engine.insert_many e c (List.init 20_000 (fun n -> d [ ("_id", i n); ("n", i (n mod 7)) ])));
      Elsewhere.use 2;
      let home = Domain.self () and seen = Atomic.make false and heard = Atomic.make false in
      let pace () = if Elsewhere.go () && away ~from:home && not (Atomic.exchange seen true) then until heard in
      let read, () =
        Eio.Fiber.pair
          (fun () -> Engine.aggregate e ~pace c [ d [ ("$match", d [ ("n", d [ ("$gt", i 0) ]) ]) ]; d [ ("$group", d [ ("_id", s "$n"); ("sum", d [ ("$sum", i 1) ]) ]) ] ])
          (fun () -> while not (Atomic.get seen) do Eio_unix.sleep 0.0005 done; Atomic.set heard true)
      in
      check_eq "it is the same" ~show:string_of_int ~expected:6 ~got:(List.length read);
      check "it was elsewhere" (Atomic.get seen);
      check "and is back" (Domain.self () = home);
      (* the writer is one of this domain *)
      let stayed = ref true in
      let pace () = ignore (Elsewhere.go ()); if away ~from:home then stayed := false in
      ignore (Engine.update e ~pace c ~multi:true ~upsert:false (d [ ("n", i 3) ]) (d [ ("$set", d [ ("m", i 1) ]) ]));
      Engine.together e (fun tx -> ignore (Engine.count e ~tx ~pace c (d [ ("n", i 3) ])));
      check "a write stays" !stayed)

let%test_unit "what it waits for it waits for here" =
  Eio_main.run (fun _ ->
      Elsewhere.use 2;
      let home = Domain.self () and key = Eio.Fiber.create_key () and there = ref [] in
      let note what = there := (what, away ~from:home) :: !there in
      let told, tell = Eio.Promise.create () in
      let work () =
        note "begins";
        check "it goes" (Elsewhere.go ());
        note "went";
        check "and is there" (Elsewhere.go ());
        check_eq "it is the same fiber" ~show:(Option.value ~default:"none") ~expected:(Some "mine") ~got:(Eio.Fiber.get key);
        note "still";
        Eio.Fiber.yield ();
        note "waited";
        ignore (Elsewhere.go () : bool);
        let both = Eio.Fiber.pair (fun () -> Eio.Promise.await told) (fun () -> Eio.Promise.resolve tell 7; 8) in
        note "two";
        ignore (Elsewhere.go () : bool);
        both
      in
      let got = Eio.Fiber.with_binding key "mine" (fun () -> Elsewhere.able work) in
      check "it has its result" (got = (7, 8));
      check "here and there" (List.rev !there = [ ("begins", false); ("went", true); ("still", true); ("waited", false); ("two", false) ]))

let%test_unit "whoever counts for each domain hears where it goes on" =
  Eio_main.run (fun _ ->
      Elsewhere.use 1;
      let home = Domain.self () and heard = ref [] in
      let note what = heard := (what ^ if away ~from:home then " there" else " here") :: !heard in
      let leave () = note "leaves"; fun () -> note "comes" in
      let go () = check "it goes" (Elsewhere.go ~leave ()) in
      Elsewhere.able (fun () -> go (); go (); Eio.Fiber.yield (); note "waited"; go ());
      check_raises "and as it fails" (( = ) Exit) (fun () -> Elsewhere.able (fun () -> go (); raise Exit));
      Elsewhere.use 0;
      check_eq "in this order" ~show:(String.concat ", ")
        ~expected:[ "leaves there"; "comes here"; "waited here"; "leaves there"; "comes here"; "leaves there"; "comes here" ] ~got:(List.rev !heard))

exception Mine

let%test_unit "it ends as it would here" =
  Eio_main.run (fun _ ->
      Elsewhere.use 1;
      let cleaned = Atomic.make 0 in
      let work f = Elsewhere.able (fun () -> Fun.protect ~finally:(fun () -> Atomic.incr cleaned) (fun () -> check "it goes" (Elsewhere.go ()); f ())) in
      check_raises "with its exception" (( = ) Mine) (fun () -> work (fun () -> raise Mine));
      let rec for_ever () = if Elsewhere.go () then for_ever () in
      Eio.Fiber.first (fun () -> work for_ever) (fun () -> Eio_unix.sleep 0.005);
      check_eq "both have put away what they had" ~show:string_of_int ~expected:2 ~got:(Atomic.get cleaned);
      let second () = Elsewhere.able (fun () -> Elsewhere.go ()) in
      let over = Atomic.make false in
      let (), full =
        Eio.Fiber.pair (fun () -> work (fun () -> until over)) (fun () -> let goes = second () in Atomic.set over true; goes)
      in
      check "there is room for one" (not full);
      check "and then for another" (second ());
      Elsewhere.use 0;
      check "or for none" (not (second ())));
  check "outside of Eio it stays" (Elsewhere.use 1; Elsewhere.able (fun () -> not (Elsewhere.go ())));
  check "so does what is not able to" (not (Elsewhere.go ()))
