(* The threads that help in a calculation are not there in a process that was forked, not even if they were in the middle of it. *)
open Hunt_unit
module L = Burrow_lmdb

let d = Bson.doc
let few = 30_000
let key k = Printf.sprintf "%06d" k
let document k = Codec.encode (d [ ("a", Bson.int (k mod 100)); ("b", Bson.int k) ])
let by =
  let sum = d [ ("$sum", Bson.str "$b") ] in
  fst (Option.get (Query.Aggregate.grouping (Query.Aggregate.compile [ d [ ("$group", d [ ("_id", Bson.str "$a"); ("sum", sum) ]) ] ])))

(* of a, a + 100, a + 200 and so on *)
let expected n =
  let each = n / 100 in
  List.init 100 (fun a -> d [ ("_id", Bson.int a); ("sum", Bson.int ((each * a) + (100 * each * (each - 1) / 2))) ])

let with_table ?(n = few) f =
  let dir = Filename.temp_dir "burrow-forks" "" in
  let env = L.env_open dir ~map_size:(1 lsl 30) ~max_dbs:2 ~max_readers:10 ~syncs:false in
  let txn = Option.get (L.write env) in
  let table = Option.get (L.dbi_open txn "t" ~create:true) in
  for k = 0 to n - 1 do L.put txn table (key k) (document k) done;
  ignore (L.commit txn);
  let txn = L.read env in
  Fun.protect (fun () -> f txn table) ~finally:(fun () ->
      L.abort txn;
      L.env_close env;
      Array.iter (fun name -> Sys.remove (Filename.concat dir name)) (Sys.readdir dir);
      Unix.rmdir dir)

(* [then_] is called now and then, once others help *)
let sums ?(then_ = ignore) (txn, table) =
  let asked, outputs = Option.get (Query.Calculation.of_grouping by) and pace = ref ignore in
  let t = Calculate.begin_ ~pace:(fun () -> !pace ()) ~matches:(Fun.const true) asked in
  pace := (fun () -> if Calculate.was_shared t then then_ ());
  Fun.protect ~finally:(fun () -> Calculate.close t) @@ fun () ->
  let everything : Scan.run = { table; index = false; prefix = 0; ranges = [ ({ lo = ""; hi = None }, false) ]; values = []; inside = [] } in
  let all : Scan.part = { backwards = false; runs = [ everything ]; certain = true; key = None } in
  let scan = Scan.open_ txn ~records:table { once = Never; each = 0; nulls = 0; whole = max_int } ~at_once:256 [ all ] in
  Fun.protect ~finally:(fun () -> Scan.close scan) (fun () -> Calculate.follow ~helpers:3 t scan);
  check "others have helped" (Calculate.was_shared t);
  List.of_seq (Calculate.groups t by outputs)

let are_right what table = check what (sums table = expected few)

(* a child has to have done what it is there for before a minute is over *)
let fork f =
  match Unix.fork () with
  | 0 ->
    ignore (Unix.alarm 60);
    Unix._exit (match f () with () -> 0 | exception e -> prerr_endline (Printexc.to_string e); 1)
  | pid -> pid

let ends_well pid = check "it ends well" (snd (Unix.waitpid [] pid) = WEXITED 0)
let of_its_own () = with_table (fun txn table -> are_right "its own" (txn, table))

let%test_unit "a child finds others that help it" =
  with_table (fun txn table ->
      are_right "before" (txn, table);
      ends_well (fork of_its_own);
      are_right "and after" (txn, table))

let%test_unit "it can be forked while they are at it" =
  with_table (fun txn table ->
      let is_over = Atomic.make false and failed = Atomic.make None in
      let go_on () = while not (Atomic.get is_over) do are_right "of the other thread" (txn, table) done in
      let other = Thread.create (fun () -> try go_on () with e -> Atomic.set failed (Some e)) () in
      Fun.protect (fun () -> List.iter ends_well (List.init 10 (fun _ -> Unix.sleepf 0.003; fork of_its_own))) ~finally:(fun () ->
          Atomic.set is_over true;
          Thread.join other);
      Option.iter raise (Atomic.get failed))

let%test_unit "a calculation does not go on in the child" =
  let n = 200_000 and child = ref 0 in
  with_table ~n (fun txn table ->
      let then_ () = if !child = 0 then match Unix.fork () with 0 -> child := -1; ignore (Unix.alarm 60) | pid -> child := pid in
      match sums ~then_ (txn, table) with
      | _ when !child < 0 -> Unix._exit 1
      | found -> check "it does in the parent" (found = expected n); check "it was in the middle of it" (!child > 0); ends_well !child
      | exception L.Error _ when !child < 0 -> of_its_own (); Unix._exit 0)

let () = exit (run ())
