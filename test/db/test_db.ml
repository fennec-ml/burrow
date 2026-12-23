open Burrow_db

let equal what expected got = Hunt_unit.check_eq what ~expected ~got

let on_disk f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let dir = Filename.temp_dir "burrow" "" in
  let result =
    Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 10. (fun () -> f ~dir (connect ~sw ("burrow://" ^ dir ^ "/main?nosync")))
  in
  ignore (Sys.command ("rm -r " ^ Filename.quote dir));
  result

let doc = Bson.doc
let some = doc [ ("n", Bson.int 1) ]
let every = doc []

let%test_unit "the contract, in memory" = (let db = in_memory () in Contract.run db; Contract.undone db)
let%test_unit "the contract, in memory, under a scheduler" = Eio_main.run (fun _ -> let db = in_memory () in Contract.run db; Contract.together db)
let%test_unit "the contract, on disk" = on_disk (fun ~dir:_ db -> Contract.run db; Contract.undone db; Contract.together db)

let%test_unit "a collection is the same one however often it is opened" =
  let db = in_memory () in
  ignore (insert (collection db "a") some);
  equal "seen through another handle" 1 (count (collection db "a") every);
  equal "another database is another one" 0 (count (collection (in_memory ()) "a") every)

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

let%test_unit "an address with a mistake, or a server without its driver, is refused with the reason" =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let why address = match connect ~sw address with _ -> "" | exception (Invalid_argument why | Failure why) -> why in
  equal "a mistake" true (Hunt_unit.contains (why "burow:///x") "burrow://");
  equal "a port without a network" true (Hunt_unit.contains (why "burrow://:0/tmp/x/main") "~net");
  equal "no driver" true (Hunt_unit.contains (why "mongodb://localhost") "burrow-mongoc")

let () = exit (Hunt_unit.run ())
