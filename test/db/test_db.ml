open Burrow_db

let equal what expected got = Hunt_unit.check_eq what ~expected ~got

let on_disk f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let dir = Filename.temp_dir "burrow" "" in
  let result =
    Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 60. (fun () -> f ~dir (connect ~sw ("burrow://" ^ dir ^ "/main?nosync")))
  in
  ignore (Sys.command ("rm -r " ^ Filename.quote dir));
  result

(* An observer that has to look at the disk for longer lets others go on meanwhile, and so whoever has written can be there before it. *)
let settle is_so =
  let rec go tries = if tries > 0 && not (is_so ()) then begin Eio_unix.sleep 0.001; go (tries - 1) end in
  go 5000

let doc = Bson.doc
let some = doc [ ("n", Bson.int 1) ]
let every = doc []

let%test_unit "the contract, in memory" = (let db = in_memory () in Contract.run db; Contract.undone db)
let%test_unit "the contract, in memory, under a scheduler" = Eio_main.run (fun _ -> let db = in_memory () in Contract.run db; Contract.together db)
let%test_unit "the contract, on disk" = on_disk (fun ~dir:_ db -> Contract.run ~settle db; Contract.undone db; Contract.together db)

let%test_unit "a collection is the same one however often it is opened" =
  let db = in_memory () in
  ignore (insert (collection db "a") some);
  equal "seen through another handle" 1 (count (collection db "a") every);
  equal "another database is another one" 0 (count (collection (in_memory ()) "a") every)

let%test_unit "a list is told once for all that a commit changes" =
  let once db =
    let c = collection db "a" and told = ref [] in
    let h = subscribe c (Backend.query ()) (fun docs -> told := List.length docs :: !told) in
    transaction (fun () -> ignore (insert_many c [ some; some ]); ignore (insert c some));
    ignore (remove c every);
    equal "a transaction, and a write of many" [ 0; 3; 0 ] !told;
    h.stop ()
  in
  once (in_memory ());
  on_disk (fun ~dir:_ db -> once db)

let%test_unit "a list is right in the end, whichever domain has written" =
  let c = collection (in_memory ()) "a" and last = ref [] in
  let in_order = Backend.query ~sort:(doc [ ("n", Bson.int 1) ]) () in
  let h = subscribe c in_order (fun docs -> last := docs) in
  let write domain () = for i = 1 to 100 do ignore (insert c (doc [ ("n", Bson.int ((4 * i) + domain)) ])) done in
  List.iter Domain.join (List.init 4 (fun domain -> Domain.spawn (write domain)));
  equal "all of them" 400 (List.length !last);
  equal "as they are found" (find c in_order) !last;
  h.stop ()

(* [inside] is a transaction that waits, after it has written, until [meanwhile] is over *)
let while_open c ~inside ~meanwhile =
  let written, tell_written = Eio.Promise.create () and go_on, let_go = Eio.Promise.create () in
  Eio.Fiber.both
    (fun () -> transaction (fun () -> ignore (insert c some); Eio.Promise.resolve tell_written (); Eio.Promise.await go_on; inside ()))
    (fun () -> Eio.Promise.await written; meanwhile (); Eio.Promise.resolve let_go ())

let%test_unit "in memory several transactions are open at the same time, and none sees what another one writes" =
  Eio_main.run @@ fun _ ->
  let c = collection (in_memory ()) "a" in
  while_open c
    ~inside:(fun () -> equal "its own, and nothing that came later" 1 (count c every))
    ~meanwhile:(fun () ->
      equal "nothing of an open one" 0 (count c every);
      transaction (fun () -> ignore (insert c some); equal "nor in another" 1 (count c every));
      ignore (insert c some));
  equal "all of them are there" 3 (count c every)

let%test_unit "one that fails takes nothing with it that others have written" =
  Eio_main.run @@ fun _ ->
  let c = collection (in_memory ()) "a" in
  let kept = doc [ ("_id", Bson.str "kept") ] in
  (try while_open c ~inside:(fun () -> raise Exit) ~meanwhile:(fun () -> ignore (insert c kept)) with Exit -> ());
  equal "only its own is gone" [ kept ] (find c (Backend.query ()))

let%test_unit "without a scheduler a transaction belongs to the thread that began it" =
  let as_domain f = let d = Domain.spawn f in fun () -> Domain.join d in
  let as_thread f = let t = Thread.create f () in fun () -> Thread.join t in
  let beside start =
    let c = collection (in_memory ()) "a" in
    let written = Semaphore.Binary.make false and go_on = Semaphore.Binary.make false in
    let wait_for_end =
      start (fun () -> transaction (fun () -> ignore (insert c some); Semaphore.Binary.release written; Semaphore.Binary.acquire go_on))
    in
    Semaphore.Binary.acquire written;
    equal "this one is in none" (false, 0) (in_transaction (), count c every);
    (try transaction (fun () -> ignore (insert c some); equal "its own" 1 (count c every); raise Exit) with Exit -> ());
    Semaphore.Binary.release go_on;
    wait_for_end ();
    equal "what the other wrote" 1 (count c every)
  in
  beside as_domain;
  beside as_thread

let%test_unit "a transaction does not reach into a second database on disk" =
  on_disk (fun ~dir db ->
      Eio.Switch.run @@ fun sw ->
      let other = collection (connect ~sw ("burrow://" ^ dir ^ "/other?nosync")) "a" and c = collection db "a" in
      let both () =
        transaction (fun () ->
            ignore (insert c some);
            insert other some)
      in
      equal "refused" true (Option.is_some (Hunt_unit.raised both));
      equal "nothing was written" (0, 0) (count c every, count other every))

let%test_unit "a fiber that outlives the transaction it began in writes for itself" =
  on_disk (fun ~dir:_ db ->
      let c = collection db "a" in
      Eio.Switch.run (fun sw ->
          let go, let_go = Eio.Promise.create () in
          transaction (fun () ->
              ignore (insert c some);
              Eio.Fiber.fork ~sw (fun () ->
                  Eio.Promise.await go;
                  ignore (insert c some)));
          Eio.Promise.resolve let_go ());
      equal "both writes are there" 2 (count c every);
      transaction (fun () -> ignore (insert c some)))

let%test_unit "and so does one that writes while it is committed" =
  on_disk (fun ~dir _ ->
      Eio.Switch.run @@ fun sw ->
      let c = collection (connect ~sw ("burrow://" ^ dir ^ "/waits?sync=full")) "a" in
      let other =
        transaction (fun () ->
            ignore (insert c some);
            Eio.Fiber.fork_promise ~sw (fun () -> Eio.Fiber.yield (); ignore (insert c some)))
      in
      Eio.Promise.await_exn other;
      ignore (insert c some);
      equal "all of them are there" 3 (count c every))

(* how often another fiber could go on meanwhile *)
let turns_beside f =
  let over = ref false and turns = ref 0 in
  Eio.Fiber.both (fun () -> f (); over := true) (fun () -> while not !over do incr turns; Eio.Fiber.yield () done);
  !turns

let%test_unit "what takes long lets others go on" =
  on_disk (fun ~dir:_ db ->
      let c = collection db "a" and many = 4000 in
      let numbers = doc [ ("$range", Bson.array [ Int 0; Int 200 ]) ] in
      let costly = doc [ ("$expr", doc [ ("$gt", Bson.array [ doc [ ("$size", doc [ ("$filter", doc [ ("input", numbers); ("cond", Bson.str "$$this") ]) ]) ]; Int 0 ]) ]) ] in
      (* whoever is done after a few milliseconds may keep them *)
      let long what f =
        let began = Unix.gettimeofday () in
        let turns = turns_beside f in
        let took = (Unix.gettimeofday () -. began) *. 1000. in
        Hunt_unit.check (Printf.sprintf "%s: others had %d turns in %.0f ms" what turns took) (turns > 1 || took < 10.)
      in
      let all what f = long what (fun () -> equal what many (f ())) in
      all "insert_many" (fun () -> List.length (insert_many c (List.init many (fun n -> doc [ ("n", Bson.int n) ]))));
      all "count" (fun () -> count c costly);
      all "find" (fun () -> List.length (find c (Backend.query ~selector:costly ())));
      all "iter" (fun () -> let n = ref 0 in iter ~size:10 c (Backend.query ~selector:costly ()) (fun _ -> incr n); !n);
      all "distinct" (fun () -> List.length (distinct c "n" costly));
      all "aggregate" (fun () -> List.length (aggregate c [ doc [ ("$match", costly) ] ]));
      all "update" (fun () -> update c ~multi:true ~upsert:false costly (doc [ ("$inc", doc [ ("n", Int 1) ]) ]));
      equal "but nobody in a transaction" true (turns_beside (fun () -> transaction (fun () -> equal "count" many (count c costly))) <= 2);
      all "remove" (fun () -> remove c costly))

let%test_unit "what an address opens on disk has an engine, which copies it" =
  equal "one in memory has none" true (engine (in_memory ()) = None);
  on_disk (fun ~dir db ->
      ignore (insert (collection db "a") some);
      let copy = Filename.concat dir "copies/today" in
      let make () = Burrow.Engine.backup (Option.get (engine db)) copy in
      make ();
      Hunt_unit.check_raises "a second one is not written over it" (function Sys_error _ -> true | _ -> false) make;
      ignore (insert (collection db "a") some);
      Eio.Switch.run (fun sw -> equal "the copy is a database" 1 (count (collection (connect ~sw ("burrow://" ^ copy)) "a") every)))

let%test_unit "an address with a mistake, or a server without its driver, is refused with the reason" =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let why address = match connect ~sw address with _ -> "" | exception (Invalid_argument why | Failure why) -> why in
  equal "a mistake" true (Hunt_unit.contains (why "burow:///x") "burrow://");
  equal "a file as SQLite has it" true (Hunt_unit.contains (why ("burrow://" ^ Filename.get_temp_dir_name () ^ "/shop.db")) "\"shop.db\" cannot be one");
  equal "a port without a network" true (Hunt_unit.contains (why "burrow://:0/tmp/x/main") "~net");
  equal "no driver" true (Hunt_unit.contains (why "mongodb://localhost") "burrow-mongoc")

let () = exit (Hunt_unit.run ())
