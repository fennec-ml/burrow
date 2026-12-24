(* Indexes that are being built, and who comes meanwhile: whoever wants the same one, drops it, or wants the collection to be another. *)
open Support

let code f = match f () with _ -> 0 | exception Query.Refused.Refused (code, _) -> code

(* [f] is called when the build has begun, which goes on when it is done. What that is refused with, or 0. The build can be asked in the middle of what it
   writes: it does not wait there, for nobody else can write before that is done, and [f] comes after it. *)
let while_built db c names f =
  let begun () = Engine.index_names ~unfinished:true c <> Engine.index_names c and is_done = ref false in
  let build () =
    let step () = if begun () then while not (!is_done || Engine.others_wait db) do Eio.Fiber.yield () done in
    Turns.taking step (fun () -> Engine.create_indexes db c (List.map (fun name -> Query.Key.spec ~name (d [ (name, up) ])) names))
  in
  let meanwhile () =
    while not (begun ()) do Eio.Fiber.yield () done;
    Engine.together db ignore;
    Fun.protect ~finally:(fun () -> is_done := true) f
  in
  fst (Eio.Fiber.pair (fun () -> code build) meanwhile)

(* f db c, where [c] has more documents than are looked at in one transaction *)
let with_many f = with_db (fun db -> let c = Engine.collection db "t" in ignore (Engine.insert_many db c (List.init 3000 (fun n -> d [ ("_id", i n); ("a", i (n mod 7)); ("b", i n) ]))); f db c)

let shows = check_eq ~show:(String.concat " ")
let index db c name = Engine.ensure_index db c ~name ~keys:(d [ (name, up) ]) ~unique:false ~sparse:false

let%test_unit "whoever wants the same one waits for it" =
  with_many (fun db c ->
      let others = ref [] in
      let second () = index db c "a"; others := Engine.index_names c :: !others in
      Eio.Switch.run (fun sw ->
          let ended = while_built db c [ "a" ] (fun () -> Eio.Fiber.fork ~sw second; Eio.Fiber.fork ~sw second; Eio.Fiber.yield ()) in
          check "it was built" (ended = 0));
      check "each of them could use it" (!others = [ [ "a" ]; [ "a" ] ]);
      check "it is right" (Check.is_sound (Engine.check db c)))

let%test_unit "it can be dropped, and made again" =
  with_many (fun db c ->
      let ended = while_built db c [ "a" ] (fun () -> Engine.drop_index db c ~name:"a"; shows "it is gone" ~expected:[] ~got:(Engine.index_names ~unfinished:true c)) in
      check "who has built it hears of that" (ended = 276);
      let ended = while_built db c [ "a" ] (fun () -> Engine.drop_index db c ~name:"a"; Eio.Fiber.yield ()) in
      check "once more" (ended = 276);
      index db c "a";
      check "all of it is there" (Check.is_sound (Engine.check db c) && Engine.index_names c = [ "a" ]))

let%test_unit "those that are built together go together" =
  with_many (fun db c ->
      index db c "x";
      let half () = List.iter (fun names -> refused 27 (fun () -> Engine.drop_indexes db ~names c)) [ [ "a" ]; [ "b" ]; [ "a"; "b"; "x" ] ] in
      check "both are there" (while_built db c [ "a"; "b" ] half = 0 && Engine.index_names c = [ "x"; "a"; "b" ]);
      Engine.drop_indexes db ~names:[ "a"; "b" ] c;
      check "neither is" (while_built db c [ "a"; "b" ] (fun () -> Engine.drop_indexes db ~names:[ "b"; "a" ] c) = 276);
      shows "but for the other one" ~expected:[ "x" ] ~got:(Engine.index_names ~unfinished:true c);
      check "none is" (while_built db c [ "a"; "b" ] (fun () -> Engine.drop_indexes db c) = 276);
      shows "not even that" ~expected:[] ~got:(Engine.index_names ~unfinished:true c))

let%test_unit "the collection stays as it is until then, or goes" =
  with_many (fun db c ->
      let changes () =
        List.iter (refused 12587)
          [ (fun () -> Engine.rename_collection db "t" ~into:"other"); (fun () -> Engine.cap db c ~size:10_000); (fun () -> Engine.rebuild_indexes db c (fun _ -> true));
            (fun () -> Engine.modify db c (d [ ("validator", d [ ("a", i 1) ]) ])) ]
      in
      check "it is built" (while_built db c [ "a" ] changes = 0);
      let goes () = Engine.drop_collection db "t"; ignore (Engine.insert db c (d [ ("_id", i 1) ])) in
      check "it is not" (while_built db c [ "b" ] goes = 276);
      shows "nor is it in the new one" ~expected:[] ~got:(Engine.index_names ~unfinished:true c))

(* the time of whoever builds them is over, at each step *)
let%test_unit "one that is not finished leaves nothing" =
  with_many (fun db c ->
      let left = ref 0 in
      let step () = decr left; if !left = 0 then Query.Refused.refuse 50 "operation exceeded time limit" in
      let rec go steps =
        left := steps;
        match Turns.taking step (fun () -> Engine.create_indexes db c [ Query.Key.spec ~name:"a" (d [ ("a", up) ]); Query.Key.spec ~name:"u" ~unique:true (d [ ("b", up) ]) ]) with
        | () -> steps
        | exception Query.Refused.Refused (50, _) ->
          shows (Printf.sprintf "after %d steps" steps) ~expected:[] ~got:(Engine.index_names ~unfinished:true c);
          go (steps + 1)
      in
      check "it can end at several" (go 1 > 2);
      check "both are there" (Engine.index_names c = [ "a"; "u" ] && Check.is_sound (Engine.check db c)))
