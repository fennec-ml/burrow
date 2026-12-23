(* The table layer: ranges both ways, transactions that see nothing of each other, and no harm from errors. *)
open Support

let with_store f =
  eio (fun _ ->
      let dir = directory () in
      Unix.mkdir dir 0o700;
      let store = Store.open_ ~durability:No_sync dir in
      Fun.protect ~finally:(fun () -> Store.close store) (fun () -> f store))

let write store f =
  let txn = Store.begin_write store in
  match f txn with v -> ignore (Store.commit txn); v | exception e -> Store.abort txn; raise e

let letters = [ "a"; "b"; "ba"; "c"; "d" ]

let filled store =
  write store (fun txn ->
      let t = Store.db txn "t" in
      List.iter (fun k -> Store.put txn t k (String.uppercase_ascii k)) letters;
      t)

let%test_unit "ranges, forwards and backwards" =
  with_store (fun store ->
      let t = filled store in
      let scan ?rev lo hi = Store.read store (fun txn -> List.of_seq (Seq.map fst (Store.entries_of txn t ?rev { lo; hi }))) in
      let is what expected got = check_eq what ~show:(String.concat " ") ~expected ~got in
      is "all" letters (scan "" None);
      is "all, back" (List.rev letters) (scan ~rev:true "" None);
      is "b to c" [ "b"; "ba" ] (scan "b" (Some "c"));
      is "b to c, back" [ "ba"; "b" ] (scan ~rev:true "b" (Some "c"));
      is "between keys" [ "ba"; "c" ] (scan "b\000" (Some "cc"));
      is "back from beyond the last" [ "d" ] (scan ~rev:true "cc" (Some "z"));
      is "nothing there" [] (scan "x" None);
      Store.read store (fun txn ->
          check_eq "counted" ~show:string_of_int ~expected:3 ~got:(Store.count txn t { lo = "b"; hi = Some "d" });
          check_eq "counted up to 2" ~show:string_of_int ~expected:2 ~got:(Store.count txn t ~most:2 Store.everything);
          check_eq "entries" ~show:string_of_int ~expected:5 ~got:(Store.entries txn t)))

let%test_unit "a table of many entries, to its end" =
  with_store (fun store ->
      let all = List.init 20_000 (Printf.sprintf "%05d") in
      let t = write store (fun txn -> let t = Store.db txn "t" in List.iter (fun k -> Store.put txn t k k) all; t) in
      let read ?rev ?most () = Store.read store (fun txn -> List.of_seq (Seq.map fst (Store.entries_of txn t ?rev ?most Store.everything))) in
      check "forwards" (read () = all);
      check "backwards" (read ~rev:true () = List.rev all);
      check "the first of them" (read ~most:777 () = List.filteri (fun i _ -> i < 777) all))

let%test_unit "records of any size, at any place" =
  with_store (fun store ->
      for seed = 1 to 12 do
        Random.init seed;
        write store (fun txn ->
            let t = Store.db txn (string_of_int seed) in
            (* now and then what is put into a page fills it to the last byte *)
            let size () = if Random.int 10 = 0 then Random.int 8000 else Random.int 60 in
            for _ = 1 to 3000 do Store.put txn t (Printf.sprintf "%05d" (Random.int 5000)) (String.make (size ()) 'x') done)
      done)

let%test_unit "a reader keeps its state, and is used again" =
  with_store (fun store ->
      let t = filled store in
      Store.read store (fun txn ->
          let first = Store.id txn in
          write store (fun w -> Store.put w t "a" "new"; check "the next number" (Store.id w = first + 1));
          check "still the old one" (Store.get txn t "a" = Some "A");
          Store.read store (fun txn -> check "another sees the new one" (Store.get txn t "a" = Some "new")));
      Store.read store (fun txn -> check "and so does the first the next time" (Store.get txn t "a" = Some "new")))

let%test_unit "a child fails alone" =
  with_store (fun store ->
      let t = filled store in
      write store (fun w ->
          let c = Store.child w in
          Store.put c t "x" "1";
          Store.abort c;
          let c = Store.child w in
          check "added" (Store.add c t "y" "2");
          check "not twice" (not (Store.add c t "y" "3"));
          Store.commit_child c ~into:w);
      Store.read store (fun txn -> check "only the second" (Store.get txn t "x" = None && Store.get txn t "y" = Some "2")))

let%test_unit "a scan that is left early, or by an exception, leaves nothing open" =
  with_store (fun store ->
      let t = filled store in
      for _ = 1 to 2000 do
        Store.read store (fun txn -> ignore (Seq.uncons (Store.entries_of txn t Store.everything)));
        try Store.read store (fun txn -> Seq.iter (fun _ -> raise Exit) (Store.entries_of txn t Store.everything)) with Exit -> ()
      done)

let%test_unit "readers in several domains" =
  with_store (fun store ->
      let t = filled store in
      let read () = for _ = 1 to 5000 do Store.read store (fun txn -> if Store.get txn t "c" <> Some "C" then failwith "lost") done in
      List.iter Domain.join (List.init 3 (fun _ -> Domain.spawn read)))

let%test_unit "a full map refuses the write and nothing else" =
  eio (fun _ ->
      let dir = directory () in
      Unix.mkdir dir 0o700;
      let store = Store.open_ ~map_size:(4 lsl 20) ~durability:No_sync dir in
      let t = write store (fun txn -> Store.db txn "t") in
      let big = String.make 200_000 'x' in
      let rec go n = match write store (fun txn -> Store.put txn t (string_of_int n) big) with () -> go (n + 1) | exception Store.Full_disk -> n in
      let n = go 0 in
      check "some went in" (n > 0);
      Store.read store (fun txn -> check_eq "all of them are there" ~show:string_of_int ~expected:n ~got:(Store.entries txn t));
      write store (fun txn -> Store.clear txn t);
      (* what a transaction frees can be used from the second after it on: a crash may still go back to the one before *)
      write store (fun txn -> Store.put txn t "small" "x");
      write store (fun txn -> Store.put txn t "again" big);
      Store.close store)

let () = exit (run ())
