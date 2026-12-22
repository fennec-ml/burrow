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

let%test_unit "the contract, in memory" = Contract.run (in_memory ())
let%test_unit "the contract, in memory, under a scheduler" = Eio_main.run (fun _ -> Contract.run (in_memory ()))
let%test_unit "the contract, on disk" = on_disk (fun ~dir:_ db -> Contract.run db)

let%test_unit "a collection is the same one however often it is opened" =
  let db = in_memory () in
  ignore (insert (collection db "a") some);
  equal "seen through another handle" 1 (count (collection db "a") every);
  equal "another database is another one" 0 (count (collection (in_memory ()) "a") every)

let%test_unit "a transaction opens a collection that exists, and refuses at once to create one" =
  on_disk (fun ~dir:_ db ->
      ignore (collection db "a");
      transaction (fun () ->
          ignore (insert (collection db "a") some);
          ignore (insert (collection db "a") some));
      equal "both are there" 2 (count (collection db "a") every);
      let create () =
        transaction (fun () ->
            ignore (insert (collection db "a") some);
            ignore (collection db "new"))
      in
      (match create () with
       | () -> failwith "created in a transaction"
       | exception Failure why -> equal "says which" true (Hunt_unit.contains why {|"new"|}));
      equal "rolled back" 2 (count (collection db "a") every);
      ignore (insert (collection db "new") some))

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

let%test_unit "an address with a mistake, or a server without its driver, is refused with the reason" =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let why address = match connect ~sw address with _ -> "" | exception (Invalid_argument why | Failure why) -> why in
  equal "a mistake" true (Hunt_unit.contains (why "burow:///x") "burrow://");
  equal "a port without a network" true (Hunt_unit.contains (why "burrow://:0/tmp/x/main") "~net");
  equal "no driver" true (Hunt_unit.contains (why "mongodb://localhost") "burrow-mongoc")

let () = exit (Hunt_unit.run ())
