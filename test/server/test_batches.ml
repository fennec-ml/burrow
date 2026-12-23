(* What a client gets of many documents, or of large ones, batch by batch. *)
open Support

let filled k size = d [ ("_id", i k); ("n", i (k mod 7)); ("t", s (String.make size (Char.chr (97 + (k mod 26))))) ]
let insert run c docs = List.iter (fun doc -> ignore (run [ ("insert", s c); ("documents", l [ doc ]) ])) docs
let documents name answer = match get ("cursor." ^ name) answer with Array docs -> docs | _ -> failwith "no batch"

(* the batches of a find or an aggregate *)
let batches ?(more = []) run c command =
  let rec go answer batch found =
    match get "cursor.id" answer with
    | Bson.Int64 0L -> List.rev (batch :: found)
    | id -> let answer = run ([ ("getMore", id); ("collection", s c) ] @ more) in go answer (documents "nextBatch" answer) (batch :: found)
  in
  let answer = run command in
  go answer (documents "firstBatch" answer) []

let same what expected got =
  check_eq (what ^ ": how many") ~show:string_of_int ~expected:(List.length expected) ~got:(List.length got);
  List.iter2 (fun a b -> check what (Bson.same a b)) expected got

let%test_unit "documents of any size, in any order, some or all at once" =
  with_client (fun _ run ->
      let sizes = [ 0; 10; 40_000; 70_000; 3; 1_100_000; 5; 65_520; 300; 2_500_000 ] in
      let all = List.mapi filled (sizes @ List.init 400 (fun k -> k)) in
      insert run "c" all;
      ignore (run [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("n", i 1); ("_id", i (-1)) ]); ("name", s "n") ] ]) ]);
      let find more = [ ("find", s "c") ] @ more in
      let size n = [ ("batchSize", i n) ] in
      List.iter
        (fun n ->
          let found = batches run "c" (find (size n)) ~more:(size n) in
          same "as they lie" all (List.concat found);
          check "each full but the last" (List.for_all (fun batch -> List.length batch = n) (List.rev (List.tl (List.rev found)))))
        [ 1; 9; 101; 5000 ];
      let ordered by = List.stable_sort by all in
      let n doc = Option.get (Bson.get_int doc "n") and id doc = Option.get (Bson.get_int doc "_id") in
      let backwards = ordered (fun a b -> compare (id b) (id a)) and by_n = ordered (fun a b -> compare (n a, - id a) (n b, - id b)) in
      same "backwards" backwards (List.concat (batches run "c" (find [ ("sort", d [ ("_id", i (-1)) ]) ])));
      same "by an index" by_n (List.concat (batches run "c" (find ([ ("sort", d [ ("n", i 1); ("_id", i (-1)) ]) ] @ size 50))));
      same "sorted" by_n (List.concat (batches run "c" (find ([ ("sort", d [ ("n", i 1); ("_id", i (-1)) ]); ("hint", d [ ("_id", i 1) ]) ] @ size 50))));
      let some = List.filteri (fun k _ -> k >= 2 && k < 42) all in
      same "from there on, so many" some (List.concat (batches run "c" (find ([ ("skip", i 2); ("limit", i 40) ] @ size 7))));
      let shown = List.map (fun doc -> d [ ("_id", i (id doc)); ("n", i (n doc)) ]) all in
      same "without the texts" shown (List.concat (batches run "c" (find ([ ("projection", d [ ("t", i 0) ]) ] @ size 300))));
      let through stages = batches run "c" [ ("aggregate", s "c"); ("pipeline", l stages); ("cursor", d (size 100)) ] in
      same "through no stage" all (List.concat (through []));
      same "through one" shown (List.concat (through [ d [ ("$unset", s "t") ] ])))

let%test_unit "a batch has 16 MB, or one document" =
  with_client (fun _ run ->
      let mega = 1024 * 1024 in
      let all = List.mapi filled [ 7 * mega; 7 * mega; 7 * mega; 15 * mega; 15 * mega; 100; 100 ] in
      insert run "c" all;
      let found = batches run "c" [ ("find", s "c") ] in
      same "all of them" all (List.concat found);
      check_eq "how many each" ~show:(fun l -> String.concat " " (List.map string_of_int l)) ~expected:[ 2; 1; 1; 3 ] ~got:(List.map List.length found))

let () = exit (run ())
