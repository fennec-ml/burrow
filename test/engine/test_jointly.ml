(* Whoever comes while somebody is in one of the same places waits, and goes with the others who do. *)
open Support

let yields n = for _ = 1 to n do Eio.Fiber.yield () done

let%test_unit "those who have waited go together" =
  eio (fun sw ->
      let all = Jointly.none () and went = ref [] and door, open_ = Eio.Promise.create () in
      let a = ref 'a' and b = ref 'b' and c = ref 'c' and e = ref 'e' in
      let work parts ~leave:_ = went := parts :: !went; Eio.Promise.await door; List.map (fun n -> if n = 3 then Error Exit else Ok (10 * n)) parts in
      let go (n, places) = Eio.Fiber.fork_promise ~sw (fun () -> Jointly.go all places n work) in
      let going = List.map go [ (1, [ a; b ]); (2, [ a ]); (3, [ b; c ]); (4, [ e ]); (5, [ c; a; b ]) ] in
      check "one is there, and the one who needs nothing of it" (List.sort compare !went = [ [ 1 ]; [ 4 ] ]);
      Eio.Promise.resolve open_ ();
      let results = List.map Eio.Promise.await going in
      check "each has its own result" (results = [ Ok 10; Ok 20; Error Exit; Ok 40; Ok 50 ]);
      check "the others went at once" (List.sort compare !went = [ [ 1 ]; [ 2; 3; 5 ]; [ 4 ] ]))

(* The first one is in [a], and the second one waits for it. *)
let%test_unit "nobody goes past one who came before" =
  eio (fun sw ->
      let all = Jointly.none () and went = ref [] in
      let a = ref 'a' and b = ref 'b' and c = ref 'c' in
      let doors = Array.init 6 (fun _ -> Eio.Promise.create ()) in
      let work parts ~leave:_ = went := parts :: !went; Eio.Promise.await (fst doors.(List.hd parts)); List.map (fun n -> Ok n) parts in
      let go (n, places) = Eio.Fiber.fork_promise ~sw (fun () -> Jointly.go all places n work) in
      let open_ n = Eio.Promise.resolve (snd doors.(n)) (); yields 5 in
      let going = List.map go [ (1, [ a ]); (2, [ b ]); (3, [ a; b ]); (4, [ b; c ]); (5, [ c ]) ] in
      check "the others wait, also for a place that is free" (List.rev !went = [ [ 1 ]; [ 2 ] ]);
      open_ 2;
      check "and when one of the two is gone" (List.length !went = 2);
      open_ 1;
      check "then all of them go" (List.rev !went = [ [ 1 ]; [ 2 ]; [ 3; 4; 5 ] ]);
      open_ 3;
      check "each has its own" (List.map Eio.Promise.await_exn going = [ 1; 2; 3; 4; 5 ]))

let%test_unit "random ones, and some give up" =
  Random.init 11;
  eio (fun _ ->
      let all = Jointly.none () and places = List.init 5 ref in
      let inside = Array.make 5 false and there = Hashtbl.create 100 and most = ref 0 and next = ref 0 in
      let some () = match List.filter (fun _ -> Random.int 3 = 0) places with [] -> [ List.hd places ] | some -> some in
      let mark parts is_there =
        let one place = check "nobody else is there" (inside.(place) <> is_there); inside.(place) <- is_there in
        List.iter one (List.sort_uniq compare (List.concat_map (fun (_, its) -> List.map ( ! ) its) parts))
      in
      let work parts ~leave =
        (* here it can be given up *)
        yields (Random.int 3);
        most := max !most (List.length parts);
        Eio.Cancel.protect (fun () ->
            mark parts true;
            yields (Random.int 4);
            mark parts false;
            if Random.bool () then leave ();
            yields (Random.int 3);
            let one (n, _) = check "once" (not (Hashtbl.mem there n)); Hashtbl.replace there n (); if n mod 7 = 0 then Error Exit else Ok n in
            List.map one parts)
      in
      let once () =
        incr next;
        let n = !next and its = some () in
        let go () = match Jointly.go all its (n, its) work with m -> if m = n then `Done else `Another | exception Exit -> `Failed in
        let how = if Random.int 4 = 0 then Eio.Fiber.first go (fun () -> yields (Random.int 6); `Gone) else go () in
        let expected = if n mod 7 = 0 then `Failed else `Done in
        check "as it was said" (how = expected || how = `Gone);
        if how <> `Gone then check "it was done" (Hashtbl.mem there n);
        yields (Random.int 5)
      in
      Eio.Fiber.all (List.init 20 (fun _ () -> for _ = 1 to 60 do once () done));
      check "many went at once" (!most > 5 && Hashtbl.length there > 900);
      check "nobody is left there" (Jointly.go all places (0, places) (fun _ ~leave:_ -> [ Ok 5 ]) = 5))
