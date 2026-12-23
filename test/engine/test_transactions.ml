(* Sessions, many writers and readers, and what survives a process that is killed. *)
open Support

let doc n more = d (("_id", i n) :: more)
let count what expected got = check_eq what ~show:string_of_int ~expected ~got

let%test_unit "a session sees its own writes, and others only once it is committed" =
  with_docs [ doc 1 [ ("n", i 1) ] ] (fun db c ->
      index db c [ ("n", up) ];
      let tx = Engine.begin_txn db in
      ignore (Engine.insert db ~tx c (doc 2 [ ("n", i 2) ]));
      ignore (Engine.update db ~tx c ~multi:false ~upsert:false (d [ ("_id", i 1) ]) (set [ ("n", i 5) ]));
      let by_n ?tx n = Engine.find db ?tx c (d [ ("n", i n) ]) in
      check_ids "inside, by index" [ "1" ] (by_n ~tx 5);
      check_ids "outside" [] (by_n 5);
      count "inside" 2 (Engine.count db ~tx c all);
      count "outside" 1 (Engine.count db c all);
      check "it is open" (Engine.transaction_held_for db <> None);
      Engine.commit_txn db tx;
      check "it is not" (Engine.transaction_held_for db = None);
      check_ids "now outside too" [ "1" ] (by_n 5))

let%test_unit "an aborted one leaves nothing, in memory neither" =
  with_db (fun db ->
      let c = Engine.collection db "new" and old = Engine.collection db "old" in
      ignore (Engine.insert db old (doc 1 [ ("tags", i 1) ]));
      index db old [ ("tags", up) ];
      let tx = Engine.begin_txn db in
      ignore (Engine.insert db ~tx c (doc 1 []));
      ignore (Engine.insert db ~tx old (doc 2 [ ("tags", l [ i 1; i 2 ]) ]));
      ignore (Engine.insert db ~tx old (d [ ("_id", s (String.make 2000 'x')) ]));
      count "in the new collection" 1 (Engine.count db ~tx c all);
      Engine.abort_txn db tx;
      check "no such collection" (Engine.collection_names db = [ "old" ]);
      count "no document" 1 (Engine.count db old all);
      (* what the index knows of its arrays has to come again *)
      ignore (Engine.insert db old (doc 2 [ ("tags", l [ i 1; i 2 ]) ]));
      check_ids "one entry of two" [ "1"; "2" ] (Engine.find db old (d [ ("tags", d [ ("$gte", i 1) ]) ]));
      ignore (Engine.insert db c (doc 1 []));
      count "the new one again" 1 (Engine.count db c all))

let%test_unit "a refused write does not end the session" =
  with_docs [ doc 1 [] ] (fun db c ->
      let tx = Engine.begin_txn db in
      ignore (Engine.insert db ~tx c (doc 2 []));
      refused 11000 (fun () -> Engine.insert db ~tx c (doc 1 []));
      ignore (Engine.insert db ~tx c (doc 3 []));
      Engine.commit_txn db tx;
      check_ids "all but the refused" [ "1"; "2"; "3" ] (Engine.find db c all))

let%test_unit "many fibers write and read at once" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      index db c [ ("f", up) ];
      Eio.Fiber.all
        (List.init 16 (fun f () ->
             for n = 0 to 49 do
               ignore (Engine.insert db c (doc ((100 * f) + n) [ ("f", i f); ("hits", i 0) ]));
               count "its own so far" (n + 1) (Engine.count db c (d [ ("f", i f) ]))
             done));
      count "all" 800 (Engine.count db c all);
      Eio.Fiber.all (List.init 50 (fun _ () -> ignore (Engine.update db c ~multi:false ~upsert:false (d [ ("_id", i 0) ]) (d [ ("$inc", d [ ("hits", i 1) ]) ]))));
      check "no increment is lost" (Engine.find_one db c (d [ ("_id", i 0) ]) = Some (doc 0 [ ("f", i 0); ("hits", i 50) ])))

let%test_unit "readers in other domains while the catalog changes" =
  with_docs (List.init 300 (fun n -> doc n [ ("n", i (n mod 10)) ])) (fun db c ->
      let stop = Atomic.make false and wrong = Atomic.make 0 in
      let reader () =
        while not (Atomic.get stop) do
          if List.length (Engine.find db c (d [ ("n", i 3) ])) <> 30 then Atomic.incr wrong
        done
      in
      let readers = List.init 2 (fun _ -> Domain.spawn reader) in
      for _ = 1 to 30 do
        index db c [ ("n", up) ];
        index ~unique:true db c [ ("n", up); ("_id", up) ];
        List.iter (fun name -> Engine.drop_index db c ~name) (Engine.index_names c)
      done;
      Atomic.set stop true;
      Eio_unix.run_in_systhread (fun () -> List.iter Domain.join readers);
      count "wrong answers" 0 (Atomic.get wrong);
      let writer f = Domain.spawn (fun () -> for n = 0 to 99 do ignore (Engine.insert db c (d [ ("w", i ((100 * f) + n)) ])) done) in
      let writers = List.init 2 writer in
      Eio_unix.run_in_systhread (fun () -> List.iter Domain.join writers);
      count "written from there" 200 (Engine.count db c (d [ ("w", d [ ("$gte", i 0) ]) ])))

(* ---- other processes ------------------------------------------------------------------------------- *)

(* this program again, as another process *)
let spawn args = Unix.create_process_env Sys.executable_name [| Sys.executable_name |] (Array.append (Unix.environment ()) [| "BURROW_CHILD=" ^ args |]) Unix.stdin Unix.stdout Unix.stderr

let rec ended pid = match Unix.waitpid [] pid with _, status -> status | exception Unix.Unix_error (EINTR, _, _) -> ended pid

let child dir what =
  eio (fun sw ->
      let db = Engine.open_ ~sw ~durability:(if what = "killed" then Full else No_sync) dir in
      let c = Engine.collection db "t" in
      match what with
      | "killed" ->
        (* each number is told once its write has returned *)
        let told = open_out_gen [ Open_append; Open_creat ] 0o600 (Filename.concat dir "told") in
        index db c [ ("n", up) ];
        Eio.Fiber.all
          (List.init 8 (fun f () ->
               let rec go n =
                 ignore (Engine.insert db c (d [ ("_id", i ((n * 8) + f)); ("n", i n); ("x", s (String.make 500 'x')) ]));
                 output_string told (Printf.sprintf "%d\n" ((n * 8) + f));
                 flush told;
                 go (n + 1)
               in
               go 0))
      | _ ->
        index db c [ ("n", up) ];
        for n = 0 to 199 do ignore (Engine.insert db c (d [ ("_id", s (Printf.sprintf "%s%d" what n)); ("n", i n) ])) done;
        ignore (Engine.insert db (Engine.collection db what) (doc 1 []));
        Engine.close db)

let%test_unit "a killed process loses nothing that it was told is written" =
  let dir = directory () in
  Unix.mkdir dir 0o700;
  let pid = spawn (dir ^ ":killed") in
  let told () =
    try In_channel.with_open_bin (Filename.concat dir "told") In_channel.input_all |> String.split_on_char '\n' |> List.filter_map int_of_string_opt
    with Sys_error _ -> []
  in
  let limit = Unix.gettimeofday () +. 20. in
  while List.compare_length_with (told ()) 200 < 0 && Unix.gettimeofday () < limit do Unix.sleepf 0.01 done;
  Unix.kill pid Sys.sigkill;
  ignore (ended pid);
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      let ids = told () in
      check "it got somewhere" (List.length ids >= 200);
      List.iter (fun id -> check (Printf.sprintf "%d is there" id) (Engine.find_one db c (d [ ("_id", i id) ]) <> None)) ids;
      let all_docs = Engine.find db c all in
      count "and the index has them all" (List.length all_docs) (Engine.count db c (d [ ("n", d [ ("$gte", i 0) ]) ]));
      count "as has the log" (List.length all_docs) (List.length (List.filter (fun (e : Oplog.entry) -> e.op = Insert) (Engine.oplog_tail db ~from_lsn:0L ~limit:max_int))))

let%test_unit "two processes write to one database" =
  let dir = directory () in
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" in
      check_eq "no indexes yet" ~show:(String.concat ",") ~expected:[] ~got:(Engine.index_names c);
      let pids = List.map (fun name -> spawn (dir ^ ":" ^ name)) [ "one"; "two" ] in
      for n = 0 to 99 do ignore (Engine.insert db c (doc n [ ("n", i n) ])); Eio.Fiber.yield () done;
      List.iter (fun pid -> check "it ended well" (Eio_unix.run_in_systhread (fun () -> ended pid) = WEXITED 0)) pids;
      count "all documents" 500 (Engine.count db c all);
      count "through the index that another made" 500 (Engine.count db c (d [ ("n", d [ ("$gte", i 0) ]) ]));
      check "it is known here" (Engine.index_names c <> []);
      check "and so are the collections" (Engine.collection_names db = [ "one"; "t"; "two" ]))

let () =
  match Sys.getenv_opt "BURROW_CHILD" with
  | Some args -> let n = String.rindex args ':' in child (String.sub args 0 n) (String.sub args (n + 1) (String.length args - n - 1))
  | None -> exit (run ())
