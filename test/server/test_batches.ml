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

let%test_unit "by a condition on the _id" =
  with_client (fun _ run ->
      let all = List.init 9 (fun k -> d [ ("_id", if k < 6 then i k else s (List.nth [ "N7"; "n7"; "n8" ] (k - 6))); ("at", Date (Int64.of_int k)) ]) in
      insert run "c" all;
      let found ?(within = "c") ?(size = 2) ?(more = []) id =
        batches run within ([ ("find", s within); ("filter", d [ ("_id", id) ]); ("batchSize", i size) ] @ more) ~more:[ ("batchSize", i size) ] in
      let but k = List.filteri (fun n _ -> n <> k) all and first = List.filteri (fun n _ -> n < 4) all in
      let ask what expected condition = same what expected (List.concat (found (d condition))) in
      ask "not one" (but 3) [ ("$not", d [ ("$eq", i 3) ]) ];
      ask "not some" first [ ("$not", d [ ("$not", d [ ("$lt", i 4) ]) ]) ];
      ask "no text like it" (but 8) [ ("$not", Regex { pattern = "8"; options = "" }) ];
      ask "but one" (but 3) [ ("$ne", i 3) ];
      ask "from there on" (List.filteri (fun n _ -> n = 4 || n = 5) all) [ ("$gte", i 4) ];
      same "a text like it" (List.filteri (fun n _ -> n > 5) all) (List.concat (found (Regex { pattern = "n"; options = "i" })));
      let any_case = [ ("collation", d [ ("locale", s "en"); ("strength", i 2) ]) ] in
      same "by letters of any case" (List.filteri (fun n _ -> n = 6 || n = 7) all) (List.concat (found ~size:1 ~more:any_case (s "n7")));
      (* measurements may have the same *)
      ignore (run [ ("create", s "m"); ("timeseries", d [ ("timeField", s "at") ]) ]);
      let same_id = List.init 5 (fun k -> d [ ("at", Date (Int64.of_int k)); ("_id", i 1) ]) in
      insert run "m" same_id;
      check_eq "of several with this one" ~expected:5 ~got:(List.length (List.concat (found ~within:"m" (i 1)))))

let%test_unit "some of their fields" =
  with_client (fun _ run ->
      let nested k = d [ ("_id", i k); ("a", i (k mod 3)); ("b", d [ ("a", i k); ("c", l [ d [ ("a", i 1) ]; i 2 ]) ]); ("t", s (String.make (k * 10) 't')) ] in
      let all = List.init 500 nested in
      insert run "c" all;
      let of_stages stages = Query.Aggregate.(run (compile stages) (List.to_seq all)) in
      let through stages = List.concat (batches run "c" [ ("aggregate", s "c"); ("pipeline", l stages); ("cursor", d [ ("batchSize", i 150) ]) ]) in
      let first = [ d [ ("$match", d [ ("a", i 1) ]) ]; d [ ("$sort", d [ ("_id", i (-1)) ]) ]; d [ ("$skip", i 3) ]; d [ ("$limit", i 90) ] ] in
      List.iter
        (fun fields ->
          let spec = d fields in
          let stage = d [ ("$project", spec) ] and what = Bson.to_string spec in
          same ("of a find: " ^ what) (of_stages [ stage ]) (List.concat (batches run "c" [ ("find", s "c"); ("projection", spec) ]));
          same ("by a stage: " ^ what) (of_stages [ stage ]) (through [ stage ]);
          same ("behind others: " ^ what) (of_stages (first @ [ stage ])) (through (first @ [ stage ]));
          same ("before another: " ^ what) (of_stages [ stage; d [ ("$set", d [ ("a", i 5) ]) ] ]) (through [ stage; d [ ("$set", d [ ("a", i 5) ]) ] ]))
        [ [ ("a", i 1) ]; [ ("_id", i 0); ("t", Bool true); ("none", i 1) ]; [ ("_id", i 1) ]; [ ("a", i 0) ]; [ ("b.a", i 1) ]; [ ("a", i 1); ("m", s "$a") ];
          [ ("b", i 1); ("a", d [ ("$add", l [ s "$a"; i 1 ]) ]) ]; [ ("_id", i 0); ("a", d [ ("$literal", i 1) ]) ] ])

(* Each of them has all that the document has beside its list, so all of them can be far more than what was read. *)
let%test_unit "a document that becomes many" =
  with_client (fun _ run ->
      let filled k = d [ ("_id", i k); ("l", l (List.init (k * 37 mod 11) i)); ("m", d [ ("t", s (String.make k 't')) ]) ] in
      let all = List.init 60 filled in
      insert run "c" all;
      let also = [ d [ ("$match", d [ ("l", d [ ("$ne", i 3) ]) ]) ]; d [ ("$set", d [ ("n", d [ ("$add", l [ s "$l"; s "$_id" ]) ]) ]) ] ] in
      let unwound = d [ ("$unwind", s "$l") ] :: also in
      let expected = Query.Aggregate.(run (compile unwound) (List.to_seq all)) in
      let aggregate name size = [ ("aggregate", s name); ("pipeline", l unwound); ("cursor", d [ ("batchSize", i size) ]) ] in
      List.iter
        (fun size ->
          let found = batches run "c" (aggregate "c" size) ~more:[ ("batchSize", i size) ] in
          same (Printf.sprintf "%d at once" size) expected (List.concat found);
          check "each full but the last" (List.for_all (fun batch -> List.length batch = size) (List.rev (List.tl (List.rev found)))))
        [ 1; 2; 7; 64; 1000 ];
      (* by server and client, in megabytes *)
      let making f =
        let made () = let minor, promoted, major = Gc.counters () in (minor +. major -. promoted) /. 131072. in
        let before = made () in
        let n = List.length (documents "firstBatch" (f ())) in
        (n, made () -. before)
      in
      insert run "large" (List.init 4 (fun k -> d [ ("_id", i k); ("l", l (List.init 100 i)); ("t", s (String.make 1_000_000 't')) ]));
      let n, made = making (fun () -> run (aggregate "large" 101)) in
      check_eq "as many as a batch has room for" ~show:string_of_int ~expected:16 ~got:n;
      check (Printf.sprintf "%.0f MB for 16 of 400" made) (made < 200.);
      insert run "many" (List.init 100 (fun k -> d [ ("_id", i k); ("l", l (List.init 5000 i)) ]));
      let n, made = making (fun () -> run (aggregate "many" 101)) in
      check_eq "one batch" ~show:string_of_int ~expected:101 ~got:n;
      check (Printf.sprintf "%.0f MB for 101 of 500,000" made) (made < 100.))

(* as a mongod does *)
let%test_unit "a mistake is told by the batch that comes to it" =
  with_client (fun _ run ->
      insert run "c" (List.mapi (fun k values -> d [ ("_id", i k); ("l", l (List.map i values)) ]) [ [ 1; 2; 3 ]; [ 4; 0; 5 ]; [ 6 ] ]);
      let stages = [ d [ ("$unwind", s "$l") ]; d [ ("$set", d [ ("z", d [ ("$divide", l [ i 12; s "$l" ]) ]) ]) ] ] in
      let show l = String.concat " " (List.map string_of_int l) in
      let before (size, expected) =
        let size = ("batchSize", i size) in
        let rec go command name found =
          match run command with
          | answer -> go [ ("getMore", get "cursor.id" answer); ("collection", s "c"); size ] "nextBatch" (List.length (documents name answer) :: found)
          | exception Query.Refused.Refused (2, _) -> List.rev found
        in
        check_eq "the batches before it" ~show ~expected ~got:(go [ ("aggregate", s "c"); ("pipeline", l stages); ("cursor", d [ size ]) ] "firstBatch" [])
      in
      List.iter before [ (1, [ 1; 1; 1; 1 ]); (2, [ 2; 2 ]); (3, [ 3 ]); (4, [ 4 ]); (5, []); (101, []) ])

let%test_unit "a batch has 16 MB, or one document" =
  with_client (fun _ run ->
      let mega = 1024 * 1024 in
      let all = List.mapi filled [ 7 * mega; 7 * mega; 7 * mega; 15 * mega; 15 * mega; 100; 100 ] in
      insert run "c" all;
      let found = batches run "c" [ ("find", s "c") ] in
      same "all of them" all (List.concat found);
      check_eq "how many each" ~show:(fun l -> String.concat " " (List.map string_of_int l)) ~expected:[ 2; 1; 1; 3 ] ~got:(List.map List.length found);
      let some = List.map (fun doc -> d [ ("_id", Option.get (Bson.get doc "_id")); ("t", Option.get (Bson.get doc "t")) ]) all in
      let found = batches run "c" [ ("find", s "c"); ("projection", d [ ("t", i 1) ]) ] in
      same "with a field" some (List.concat found);
      check_eq "how many of these" ~show:(fun l -> String.concat " " (List.map string_of_int l)) ~expected:[ 2; 1; 1; 3 ] ~got:(List.map List.length found))

let%test_unit "chance chooses once, and not in each batch anew" =
  with_client (fun _ run ->
      ignore (run [ ("insert", s "c"); ("documents", l (List.init 2000 (fun k -> d [ ("_id", i k); ("n", i (k * 7 mod 2000)) ]))) ]);
      let some = d [ ("$sampleRate", Bson.float 0.5) ] and by_n = d [ ("n", i 1) ] in
      let half what found = check (what ^ ": half of them") (abs (List.length (List.concat found) - 1000) < 200) in
      half "a find" (batches run "c" [ ("find", s "c"); ("filter", some); ("sort", by_n) ]);
      half "a pipeline" (batches run "c" [ ("aggregate", s "c"); ("pipeline", l [ d [ ("$match", some) ]; d [ ("$sort", by_n) ] ]); ("cursor", d []) ]))

let%test_unit "what open cursors keep has a limit" =
  with_client (fun server run ->
      let open Burrow in
      let many k = d [ ("_id", i k); ("at", Bson.Date 0L); ("n", i (k * 7919 mod 5000)); ("t", i (k * 13 mod 5000)) ] in
      ignore (run [ ("create", s "m"); ("timeseries", d [ ("timeField", s "at") ]) ]);
      ignore (run [ ("create", s "v"); ("viewOn", s "c"); ("pipeline", l [ d [ ("$group", d [ ("_id", s "$_id"); ("n", d [ ("$sum", s "$n") ]) ]) ] ]) ]);
      List.iter (fun c -> ignore (run [ ("insert", s c); ("documents", l (List.init 5000 many)) ])) [ "c"; "m" ];
      let e = Databases.get server.databases "t" and by field = d [ (field, i 1) ] in
      let opened ?sort name =
        let from = Engine.cursor e ?sort (Engine.collection e name) (d []) in
        ignore (Engine.next from 10 : Bson.t list);
        from
      in
      let keeps ?sort name = Engine.held (opened ?sort name) in
      let is_nothing what n = check_eq what ~show:string_of_int ~expected:0 ~got:n in
      let is_much what n = check (Printf.sprintf "%s: %d bytes" what n) (n > 5000 * 20 && n < 5000 * 1000) in
      is_nothing "as they lie" (keeps "c");
      is_much "the keys of a sort" (keeps "c" ~sort:(by "n"));
      is_much "measurements" (keeps "m" ~sort:(by "n"));
      is_much "what a view has made" (keeps "v");
      ignore (run [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", by "n"); ("name", s "n") ] ]) ]);
      is_nothing "an index has the order" (keeps "c" ~sort:(by "n"));
      let cursors = Cursors.create ~most_bytes:((2 * keeps "c" ~sort:(by "t")) + 1) () in
      let add () = Cursors.add cursors ~ns:"t.c" ~owner:"" ~asked:Null (Cursors.found (opened "c" ~sort:(by "t")) ~limit:None (d [])) in
      let first = add () in
      ignore (add () : int64);
      refused 146 add;
      Cursors.kill cursors (Option.get (Cursors.find cursors ~owner:"" first));
      ignore (add () : int64))
