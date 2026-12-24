(* What it takes to answer, and an index that somebody insists on. *)
open Support

let docs = List.init 1000 (fun n -> d [ ("_id", i n); ("a", i (n mod 10)); ("c", i n); ("t", l [ i n; i (n + 1) ]) ])
let gt n = d [ ("$gt", i n) ]

let%test_unit "what was read" =
  with_docs docs (fun db c ->
      List.iter (index db c) [ [ ("a", up) ]; [ ("a", up); ("c", down) ]; [ ("t", up) ] ];
      let costs what (keys, documents) f =
        let effort = Effort.make () in
        f effort;
        check_eq what ~show:(fun (k, d) -> Printf.sprintf "%d keys, %d documents" k d) ~expected:(keys, documents) ~got:(Effort.keys effort, Effort.documents effort)
      in
      let find ?sort ?skip ?limit q effort = ignore (Engine.find db ~effort ?sort:(Option.map d sort) ?skip ?limit c (d q)) in
      costs "one by its id" (1, 1) (find [ ("_id", i 7) ]);
      costs "one that is not there" (0, 0) (find [ ("_id", i 7000) ]);
      costs "some by their ids" (9, 9) (find [ ("_id", gt 990) ]);
      costs "all" (0, 1000) (find []);
      costs "all of one value" (100, 100) (find [ ("a", i 3) ]);
      costs "the first of them" (5, 5) (find ~sort:[ ("c", up) ] ~limit:5 [ ("a", i 3) ]);
      costs "not the first of them" (8, 5) (find ~skip:3 ~limit:5 [ ("a", i 3) ]);
      costs "in another order" (100, 100) (find ~sort:[ ("x", up) ] ~limit:5 [ ("a", i 3) ]);
      costs "some values but one" (200, 200) (find [ ("a", d [ ("$gt", i 6); ("$ne", i 8) ]) ]);
      costs "once for two entries" (201, 101) (find [ ("t", gt 899) ]);
      costs "of two indexes" (102, 102) (find [ ("$or", l [ d [ ("a", i 3) ]; d [ ("t", i 5) ] ]) ]);
      costs "by an expression" (10, 10)
        (find [ ("$expr", d [ ("$and", l [ d [ ("$eq", l [ s "$a"; i 3 ]) ]; d [ ("$lt", l [ i 900; s "$c" ]) ] ]) ]) ]);
      costs "without an index" (0, 1000) (find [ ("x", i 1) ]);
      costs "what nothing can match" (0, 0) (find [ ("x", d [ ("$in", l []) ]) ]);
      let constant b = ("$expr", d [ ("$gt", l [ i 1; i (if b then 0 else 2) ]) ]) and wrong = ("$expr", d [ ("$abs", s "$_id") ]) in
      costs "a constant that nobody meets" (0, 0) (find [ ("a", i 3); constant false ]);
      costs "beside another expression" (0, 0) (find [ wrong; ("$and", l [ d [ constant false ] ]) ]);
      costs "a constant that all meet" (100, 100) (find [ ("a", i 3); constant true ]);
      costs "one of two that nobody meets" (100, 100) (find [ ("$or", l [ d [ ("a", i 3) ]; d [ constant false ] ]) ]);
      costs "counted in an index" (100, 0) (fun effort -> ignore (Engine.count db ~effort c (d [ ("a", i 3) ])));
      costs "no further than needed" (5, 0) (fun effort -> ignore (Engine.count db ~effort ~most:5 c (d [ ("a", i 3) ])));
      costs "all counted" (0, 0) (fun effort -> ignore (Engine.count db ~effort c all));
      costs "different values" (104, 104) (fun effort -> ignore (Engine.distinct db ~effort c "c" (d [ ("a", i 3) ])));
      costs "different values, by jumps" (10, 10) (fun effort -> ignore (Engine.distinct db ~effort c "a" all));
      costs "some of them" (3, 3) (fun effort -> ignore (Engine.distinct db ~effort c "a" (d [ ("a", gt 6) ])));
      costs "one of them updated" (1, 1) (fun effort -> ignore (Engine.update db ~effort c ~multi:false ~upsert:false (d [ ("a", i 3) ]) (set [ ("z", i 1) ])));
      costs "all of them removed" (100, 100) (fun effort -> ignore (Engine.remove db ~effort c (d [ ("a", i 3) ])));
      costs "no further than a batch needs" (0, 1) (fun effort -> ignore (Engine.next ~effort (Engine.cursor db c (d [ ("c", i 0) ])) 1));
      let in_parts cursor effort = while not (Engine.at_end cursor) do ignore (Engine.next ~effort cursor 7) done in
      costs "in parts" (100, 100) (in_parts (Engine.cursor db c (d [ ("a", i 4) ])));
      (* the first looks for all, and the others for what it found *)
      costs "in parts, by no index" (100, 193) (in_parts (Engine.cursor db c ~sort:(d [ ("x", up) ]) (d [ ("a", i 4) ])));
      costs "the first part of all" (7, 7) (fun effort -> ignore (Engine.next ~effort (Engine.cursor db c ~sort:(d [ ("a", up) ]) all) 7)))

let%test_unit "different values, from one to the next in an index" =
  let docs = List.init 2100 (fun n -> d ([ ("_id", i n); ("b", i (n mod 7)) ] @ if n mod 3 = 0 then [] else [ ("a", if n = 100 then Null else i (n mod 3)) ])) in
  let same what expected got = check_eq what ~show:show_docs ~expected ~got in
  List.iter
    (fun order ->
      with_docs docs (fun db c ->
          index db c order;
          let values q = Engine.distinct db c "a" (d q) and least n = ("b", d [ ("$gte", i n) ]) in
          same "a null that is there" [ Null; i 1; i 2 ] (values []);
          same "with something behind them" [ Null; i 1; i 2 ] (values [ ("a", d [ ("$in", l [ Null; i 1; i 2; i 5 ]) ]); least 2 ]);
          same "a null, but not in these" [] (values [ ("a", Null); least 3 ]);
          same "of one there is one" [ i 2 ] (values [ ("a", i 2) ]);
          same "of the other field" (List.init 7 i) (Engine.distinct db c "b" (d [ ("a", i 2) ]))))
    [ [ ("a", up); ("b", up) ]; [ ("a", down); ("b", up) ]; [ ("a", up); ("b", down) ] ]

(* As many documents as there are groups are looked at, if those are few, and then all of them have to be. *)
let%test_unit "one document of each group" =
  with_docs (List.init 3000 (fun n -> d [ ("_id", i n); ("a", i (n mod 10)); ("b", i (n mod 7)); ("c", i n) ])) (fun db c ->
      List.iter (index db c) [ [ ("a", up); ("c", down) ]; [ ("b", up) ]; [ ("c", up) ] ];
      let stage name v = d [ (name, d v) ] and first name = d [ ("$first", s name) ] in
      let costs what (groups, documents) stages =
        let effort = Effort.make () in
        let found = List.length (Engine.aggregate db ~effort c stages) in
        check_eq what ~show:(fun (n, documents) -> Printf.sprintf "%d groups, %d documents" n documents) ~expected:(groups, documents) ~got:(found, Effort.documents effort);
        check_eq (what ^ ": ways") ~show:string_of_int ~expected:1 ~got:(List.length (Effort.looks effort))
      in
      costs "only the groups" (7, 7) [ stage "$group" [ ("_id", s "$b") ] ];
      costs "some of them" (3, 3) [ stage "$match" [ ("a", gt 6) ]; stage "$group" [ ("_id", s "$a") ] ];
      costs "the newest of each" (10, 10) [ stage "$sort" [ ("c", down) ]; stage "$group" [ ("_id", s "$a"); ("last", first "$$ROOT") ] ];
      costs "the last one instead" (10, 10) [ stage "$sort" [ ("a", up); ("c", up) ]; stage "$group" [ ("_id", s "$a"); ("last", d [ ("$last", s "$c") ]) ] ];
      costs "the most of each" (10, 10) [ stage "$group" [ ("_id", d [ ("a", s "$a") ]); ("most", d [ ("$max", s "$c") ]) ] ];
      costs "in no order" (7, 7) [ stage "$group" [ ("_id", s "$b"); ("one", first "$c") ] ];
      let how_many = ("n", d [ ("$sum", i 1) ]) in
      costs "how many of each" (10, 10) [ stage "$group" [ ("_id", s "$a"); how_many ] ];
      costs "with the newest" (10, 10) [ stage "$sort" [ ("c", down) ]; stage "$group" [ ("_id", s "$a"); ("last", first "$$ROOT"); how_many ] ];
      costs "of the later ones" (10, 10) [ stage "$match" [ ("c", gt 1000) ]; stage "$group" [ ("_id", s "$a"); how_many ] ];
      costs "if something else is asked" (4, 429) [ stage "$match" [ ("a", gt 5); ("b", i 1) ]; stage "$group" [ ("_id", s "$a"); how_many ] ];
      costs "an order that no index has" (7, 3000) [ stage "$sort" [ ("c", up) ]; stage "$group" [ ("_id", s "$b"); ("one", first "$c") ] ];
      costs "not the same for both" (10, 3000) [ stage "$group" [ ("_id", s "$a"); ("most", d [ ("$max", s "$c") ]); ("least", d [ ("$min", s "$c") ]) ] ];
      costs "only of the first ones" (10, 100) [ stage "$sort" [ ("a", up); ("c", down) ]; d [ ("$limit", i 100) ]; stage "$group" [ ("_id", s "$c") ]; d [ ("$limit", i 10) ] ];
      costs "a group for each document" (3000, 3004) [ stage "$group" [ ("_id", s "$c") ] ])

let%test_unit "one document of each group, by as many fields as an index can have" =
  let names = List.init 32 (Printf.sprintf "f%d") in
  with_docs (List.init 1000 (fun n -> d (("_id", i n) :: List.map (fun name -> (name, i (n mod 4))) names))) (fun db c ->
      index db c (List.map (fun name -> (name, up)) names);
      let effort = Effort.make () in
      let groups = Engine.aggregate db ~effort c [ d [ ("$group", d [ ("_id", d (List.map (fun name -> (name, s ("$" ^ name))) names)) ]) ] ] in
      check_eq "4 of 1000" ~show:(fun (n, documents) -> Printf.sprintf "%d groups, %d documents" n documents) ~expected:(4, 4) ~got:(List.length groups, Effort.documents effort))

let%test_unit "what a pipeline takes" =
  with_docs docs (fun db c ->
      index db c [ ("a", up) ];
      let match_ q = d [ ("$match", d q) ] and other = Engine.collection db "other" in
      ignore (Engine.insert_many db other (List.init 10 (fun n -> d [ ("_id", i n); ("c", i n) ])));
      let effort = Effort.make ~stages:true () in
      let joined = d [ ("$lookup", d [ ("from", s "t"); ("localField", s "c"); ("foreignField", s "_id"); ("as", s "x") ]) ] in
      ignore (Engine.aggregate db ~effort other [ match_ [ ("c", gt 6) ]; joined; d [ ("$unwind", s "$x") ]; d [ ("$limit", i 2) ] ]);
      check_eq "every collection by itself" ~show:(fun l -> String.concat ", " (List.map (fun (name, times, documents) -> Printf.sprintf "%s %d %d" name times documents) l))
        ~expected:[ ("other", 1, 10); ("t", 3, 3) ] (* the second and the third look together *)
        ~got:(List.map (fun (look : Effort.look) -> (look.collection, look.times, look.documents)) (Effort.looks effort));
      check_eq "what comes to each stage" ~show:(fun l -> String.concat " " (List.map string_of_int l)) ~expected:[ 3; 2; 2 ] ~got:(List.map snd (Effort.stages effort));
      let effort = Effort.make ~stages:true () in
      ignore (Engine.aggregate db ~effort c [ match_ [ ("a", i 1) ]; d [ ("$group", d [ ("_id", Null); ("n", d [ ("$sum", i 1) ]) ]) ] ]);
      check "also if they are counted where they lie" (List.map snd (Effort.stages effort) = [ 100 ]))

let%test_unit "entries that are written" =
  with_docs docs (fun db c ->
      List.iter (index db c) [ [ ("a", up) ]; [ ("t", up) ] ];
      let effort = Effort.make () in
      ignore (Engine.update db ~effort c ~multi:false ~upsert:false (d [ ("_id", i 5) ]) (set [ ("t", l [ i 5; i 7; i 8 ]) ]));
      check_eq "in and out" ~show:(fun (a, b) -> Printf.sprintf "%d in, %d out" a b) ~expected:(2, 1) ~got:(Effort.entered effort, Effort.left effort))

let%test_unit "an index by its name" =
  with_docs docs (fun db c ->
      List.iter (index db c) [ [ ("a", up) ]; [ ("c", up) ]; [ ("t", up) ] ];
      let q = d [ ("a", i 3); ("c", d [ ("$lt", i 100) ]) ] in
      let uses hint =
        let effort = Effort.make () in
        let found = Engine.find db ~effort ?hint c q in
        check_ids "the same documents" (List.init 10 (fun n -> string_of_int ((10 * n) + 3))) (List.sort (fun a b -> Bson.compare (Option.get (Bson.get a "_id")) (Option.get (Bson.get b "_id"))) found);
        Effort.keys effort
      in
      check_eq "how much is read" ~show:(fun l -> String.concat " " (List.map string_of_int l)) ~expected:[ 100; 100; 100; 2000; 0 ]
        ~got:(List.map uses [ None; Some "a_1"; Some "c_1"; Some "t_1"; Some "_id_" ]);
      check_docs "one that keeps the order" [ d [ ("_id", i 999) ] ]
        (Engine.find db ~hint:"a_1" ~sort:(d [ ("c", down) ]) ~limit:1 ~fields:(d [ ("_id", i 1) ]) c all);
      refused 2 (fun () -> Engine.find db ~hint:"nope" c q);
      refused 2 (fun () -> Engine.count db ~hint:"nope" c q);
      refused 2 (fun () -> Engine.update db ~hint:"nope" c ~multi:false ~upsert:false q (set [ ("z", i 1) ])))

let%test_unit "from one of its keys to another" =
  with_docs docs (fun db c ->
      List.iter (index db c) [ [ ("c", up) ]; [ ("a", up); ("c", down) ]; [ ("t", up) ] ];
      let cursor ?hint ?min ?max ?sort ?limit q = Engine.cursor db ?hint ?min:(Option.map d min) ?max:(Option.map d max) ?sort:(Option.map d sort) ?limit c (d q) in
      let all cursor =
        let rec go () = if Engine.at_end cursor then [] else let some = Engine.next cursor 3 in some @ go () in
        go ()
      in
      let gives what expected cursor = check_ids what (List.map string_of_int expected) (all cursor) in
      gives "with the first and without the last" [ 3; 4; 5; 6 ] (cursor ~hint:"c_1" ~min:[ ("c", i 3) ] ~max:[ ("c", i 7) ] []);
      gives "to the end, those that match" [ 996; 997 ] (cursor ~hint:"c_1" ~min:[ ("c", i 996) ] [ ("c", d [ ("$lt", i 998) ]) ]);
      gives "by the ids" [ 0; 1 ] (cursor ~hint:"_id_" ~max:[ ("_id", i 2) ] []);
      gives "of two fields, one of which goes down" [ 23; 13; 3; 994; 984 ] (cursor ~hint:"a_1_c_-1" ~min:[ ("a", i 3); ("c", i 23) ] ~max:[ ("a", i 4); ("c", i 974) ] []);
      gives "backwards" [ 6; 5 ] (cursor ~hint:"c_1" ~min:[ ("c", i 3) ] ~max:[ ("c", i 7) ] ~sort:[ ("c", down) ] ~limit:2 []);
      gives "in another order" [ 10; 20; 11; 12 ] (cursor ~hint:"c_1" ~min:[ ("c", i 10) ] ~max:[ ("c", i 21) ] ~sort:[ ("a", up); ("c", up) ] ~limit:4 []);
      gives "each once" [ 9; 10; 11; 12 ] (cursor ~hint:"t_1" ~min:[ ("t", i 10) ] ~max:[ ("t", i 13) ] []);
      let refuses code ?hint ?min ?max () = refused code (fun () -> Engine.next (cursor ?hint ?min ?max []) 1) in
      refuses 291 ~min:[ ("c", i 1) ] ();
      refuses 51174 ~hint:"c_1" ~min:[ ("a", i 1) ] ();
      refuses 51174 ~hint:"a_1_c_-1" ~max:[ ("c", i 1); ("a", i 1) ] ();
      refuses 51175 ~hint:"c_1" ~min:[ ("c", i 1) ] ~max:[ ("c", i 1) ] ();
      refuses 72 ~hint:"c_1" ~min:[ ("c", s (String.make 2000 'x')) ] ())

(* As a mongod has it: a document is there if one of its entries is, and it meets the filter by whatever it has. *)
let%test_unit "from one key to another, where a document has several" =
  Random.init 25;
  let pick l = List.nth l (Random.int (List.length l)) in
  let some () = List.init (1 + Random.int 3) (fun _ -> Random.int 10) in
  let docs = List.init 60 (fun n -> (n, (if Random.bool () then some () else [ Random.int 10 ]), Random.int 3)) in
  let encoded (n, a, b) = d [ ("_id", i n); ("a", match a with [ one ] -> i one | l' -> l (List.map i l')); ("b", i b) ] in
  with_docs (List.map encoded docs) (fun db c ->
      List.iter (index db c) [ [ ("a", up) ]; [ ("a", up); ("b", down) ] ];
      let conditions = [ ("$gt", ( > )); ("$gte", ( >= )); ("$lt", ( < )); ("$lte", ( <= )); ("$eq", ( = )) ] in
      let least (_, a, _) = List.fold_left Int.min 9 a and most (_, a, _) = List.fold_left Int.max 0 a in
      let orders =
        [ ([], Fun.const 0); ([ ("a", up); ("_id", up) ], least); ([ ("a", down); ("_id", up) ], fun doc -> -most doc); ([ ("b", up); ("a", up); ("_id", up) ], fun ((_, _, b) as doc) -> (10 * b) + least doc) ]
      in
      for _ = 1 to 600 do
        let low = Random.int 9 and b = Random.int 3 and b' = Random.int 3 and value = Random.int 10 in
        let high = low + 1 + Random.int (9 - low) and both = Random.bool () in
        let is_there (_, a, own) = List.exists (fun v -> if both then (v, -own) >= (low, -b) && (v, -own) < (high, -b') else v >= low && v < high) a in
        let op, holds = pick conditions and filtered = Random.int 4 > 0 and sort, key = pick orders in
        let matches ((_, a, _) as doc) = is_there doc && ((not filtered) || List.exists (fun v -> holds v value) a) in
        let expected = List.stable_sort (fun x y -> Int.compare (key x) (key y)) (List.filter matches docs) in
        let limit = if sort = [] then 0 else Random.int 8 in
        let bound v b = ("a", i v) :: (if both then [ ("b", i b) ] else []) in
        let ids l = List.map (fun (n, _, _) -> string_of_int n) l in
        let got =
          Engine.next (Engine.cursor db ~hint:(if both then "a_1_b_-1" else "a_1") ~min:(d (bound low b)) ~max:(d (bound high b')) ~sort:(d sort) ~limit c
                         (d (if filtered then [ ("a", d [ (op, i value) ]) ] else []))) 100
        in
        let got = if sort = [] then List.sort Bson.compare got else got in
        check_ids (Printf.sprintf "from %d to %d%s, %s" low high (if both then ", with b" else "") (if filtered then op ^ " " ^ string_of_int value else "all"))
          (ids (if limit = 0 then expected else take limit expected)) got
      done)

(* As a mongod 8.3 answers it: what such an index does not have is not found either. *)
let%test_unit "an index that leaves some documents out" =
  let place x y = l [ i x; i y ] in
  let docs =
    [ d [ ("_id", i 1); ("a", i 1); ("b", i 5); ("g", place 1 1) ]; d [ ("_id", i 2); ("b", i 2); ("s", i 1); ("g", place 2 2) ];
      d [ ("_id", i 3); ("a", i 3); ("b", i 1); ("s", i 2) ]; d [ ("_id", i 4); ("a", l [ i 7; i 8 ]); ("b", i 9) ]; d [ ("_id", i 5); ("s", i 5); ("p", i 1) ] ]
  in
  with_docs docs (fun db c ->
      let index ?sparse ?partial ?hidden name keys = Engine.create_indexes db c [ Query.Key.spec ?sparse ?partial ?hidden ~name (d keys) ] in
      index "a" [ ("a", up) ];
      index "s" ~sparse:true [ ("s", up) ];
      index "partial" ~partial:(d [ ("b", gt 1) ]) [ ("b", up) ];
      index "hashed" [ ("h", s "hashed") ];
      index "place" [ ("g", s "2dsphere") ];
      index "hidden" ~hidden:true [ ("b", up); ("a", up) ];
      let finds what hint ?sort q ids = check_ids what (List.map string_of_int ids) (Engine.find db ~hint ?sort:(Option.map d sort) c (d q)) in
      finds "all that it has" "s" [] [ 2; 3; 5 ];
      finds "and that match" "s" [ ("b", gt 1) ] [ 2 ];
      finds "none without a value" "s" [ ("s", Null) ] [];
      finds "in its order" "s" ~sort:[ ("s", down) ] [] [ 5; 3; 2 ];
      finds "more than it promises to have" "partial" [ ("b", gt 0) ] [ 2; 1; 4 ];
      finds "all of these" "partial" [] [ 2; 1; 4 ];
      finds "a hash for each" "hashed" [] [ 1; 2; 3; 4; 5 ];
      finds "no order in them" "hashed" [ ("h", gt 1) ] [];
      finds "a place" "place" [ ("b", i 5) ] [ 1 ];
      finds "one of two values" "a" [ ("$or", l [ d [ ("a", i 1) ]; d [ ("b", i 9) ] ]) ] [ 1; 4 ];
      finds "every document once" "a" [] [ 2; 5; 1; 3; 4 ];
      index "wild" [ ("$**", up) ];
      finds "anything" "wild" [ ("a", i 3) ] [ 3 ];
      refused 291 (fun () -> Engine.find db ~hint:"wild" c all);
      refused 51174 (fun () -> Engine.next (Engine.cursor db ~hint:"wild" ~min:(d [ ("_id", i 1) ]) c all) 1);
      check_eq "how many it has" ~show:string_of_int ~expected:2 ~got:(Engine.count db ~hint:"place" c all);
      refused 2 (fun () -> Engine.find db ~hint:"hidden" c all);
      refused 291 (fun () -> Engine.find db ~hint:"a" c (d [ ("g", d [ ("$near", place 1 1) ]) ])))

let%test_unit "a plan without doing it" =
  with_docs docs (fun db c ->
      index db c [ ("a", up) ];
      let source ?hint q =
        match (Option.get (Engine.plan db ?hint c (d q))).scans with
        | [ { source = Records; _ } ] -> "records"
        | [ { source = Entries facts; _ } ] -> facts.spec.name
        | l -> string_of_int (List.length l)
      in
      let is expected got = check_eq "from" ~show:Fun.id ~expected ~got in
      is "a_1" (source [ ("a", i 1) ]);
      is "records" (source [ ("c", i 1) ]);
      is "records" (source ~hint:"_id_" [ ("a", i 1) ]);
      let v = Engine.collection db "v" in
      Engine.create_collection db v ~kind:(Kind.view ~on:"t" []) ();
      refused 166 (fun () -> Engine.plan db v all))
