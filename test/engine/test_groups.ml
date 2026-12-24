(* What comes behind a $group is done with the groups where they are, and what comes out of it is written there. That is seen by nobody: over a
   collection, a view and a time series it is what the stages give one after the other, as values and as bytes. *)
open Support

let n = 4000
let doc k =
  d [ ("_id", i k); ("t", Date (Int64.of_int (1000 * k))); ("m", i (k mod 3)); ("a", i (k * 7919 mod 1201)); ("b", Float (float_of_int (k mod 97) /. 4.)) ]

let docs = List.init n doc
let stage name v = d [ (name, v) ]
let group id outputs = stage "$group" (d (("_id", id) :: outputs))
let sum v = d [ ("$sum", v) ]
let by_a = group (s "$a") [ ("n", sum (i 1)); ("b", sum (s "$b")); ("last", d [ ("$last", s "$m") ]) ]
let sort fields = stage "$sort" (d fields) and limit k = stage "$limit" (i k) and match_ q = stage "$match" (d q) and count = stage "$count" (s "n")
let above k = match_ [ ("b", d [ ("$gt", i k) ]) ]

let behind =
  [ []; [ sort [ ("b", down); ("_id", up) ]; limit 10 ]; [ above 40 ]; [ above 40; count ]; [ count ]; [ sort [ ("b", up) ]; stage "$skip" (i 100); count ];
    [ group (s "$last") [ ("n", sum (s "$n")); ("groups", sum (i 1)) ]; sort [ ("_id", up) ] ];
    [ limit 700; stage "$set" (d [ ("x", sum (l [ s "$b"; i 1 ])) ]) ];
    [ above 20; sort [ ("n", down); ("_id", down) ]; stage "$project" (d [ ("n", i 1) ]) ];
    [ sort [ ("b", up) ]; group Null [ ("first", d [ ("$first", s "$_id") ]) ] ] ]

let%test_unit "whatever is read, as values and as bytes" =
  with_db (fun db ->
      let named ?kind name = let c = Engine.collection db name in Engine.create_collection db c ?kind (); c in
      let c = named "t" and series = named ~kind:(Kind.series ~meta:"m" "t") "series" in
      List.iter (fun c -> ignore (Engine.insert_many db c docs)) [ c; series ];
      let some = [ ("m", d [ ("$ne", i 1) ]) ] in
      let view = named ~kind:(Kind.view ~on:"t" [ match_ some ]) "view" in
      List.iter
        (fun (c, q) ->
          (* in the order in which they come, which is that of its buckets for a measurement *)
          let docs = Engine.find db c (d q) in
          check "some are there" (List.length docs >= n / 3);
          List.iter
            (fun behind ->
              let stages = if q = [] then by_a :: behind else match_ q :: by_a :: behind in
              let what = Printf.sprintf "%s: %s" (Engine.name c) (Bson.to_string (l stages)) in
              let expected = Query.Aggregate.(run (compile (by_a :: behind)) (List.to_seq docs)) in
              check_docs what expected (Engine.aggregate db c stages);
              check (what ^ ", as bytes") (List.map Codec.encode expected = Engine.aggregate_encoded db c stages))
            behind)
        [ (c, []); (c, some); (view, []); (view, [ ("m", i 2) ]); (series, []); (series, some) ])

let%test_unit "each stage has its documents counted, if somebody asks for that" =
  with_docs docs (fun db c ->
      let counted ~stages =
        let effort = Effort.make ~stages () in
        ignore (Engine.aggregate db ~effort c [ by_a; above 40; sort [ ("b", down) ]; limit 5 ]);
        List.map snd (Effort.stages effort)
      in
      let above = List.length (Engine.aggregate db c [ by_a; above 40 ]) in
      (* the order hands on no more than are wanted *)
      check_eq "all of them" ~show:(fun l -> String.concat " " (List.map string_of_int l)) ~expected:[ n; 1201; above; 5 ] ~got:(counted ~stages:true);
      check "or none" (List.for_all (fun k -> k = 0 || k = n) (counted ~stages:false)))

let%test_unit "groups that are written into a collection" =
  with_docs docs (fun db c ->
      let there name = Engine.find db ~sort:(d [ ("_id", up) ]) (Engine.collection db name) all in
      let stages = [ by_a; above 30; sort [ ("_id", up) ] ] in
      let expected = Engine.aggregate db c stages in
      check "none come back" (Engine.aggregate_encoded db c (stages @ [ stage "$out" (s "out") ]) = []);
      check_docs "$out" expected (there "out");
      ignore (Engine.aggregate db c (stages @ [ stage "$merge" (s "merged") ]));
      check_docs "$merge" expected (there "merged"))

let%test_unit "too many, or too large" =
  with_db ~query_limit:1000 (fun db ->
      let c = Engine.collection db "t" in
      ignore (Engine.insert_many db c docs);
      refused 292 (fun () -> Engine.aggregate db c [ by_a ]);
      refused 292 (fun () -> Engine.aggregate_encoded db c [ by_a ]);
      check "as many as there may be" (List.length (Engine.aggregate_encoded db c [ by_a; limit 1000 ]) = 1000));
  with_docs (List.init 40 (fun k -> d [ ("_id", i k); ("s", s (String.make 1_000_000 's')) ])) (fun db c ->
      let greatest = List.init 17 (fun k -> (Printf.sprintf "f%d" k, d [ ("$max", s "$s") ])) in
      let stages = [ group (d [ ("$cond", l [ d [ ("$lt", l [ s "$_id"; i 39 ]) ]; s "$_id"; i 0 ]) ]) (take 1 greatest) ] in
      check "some that are large" (List.for_all (fun doc -> String.length doc > 1_000_000) (Engine.aggregate_encoded db c stages));
      check "a value can be of any size" (List.length (Engine.aggregate db c [ group Null greatest ]) = 1);
      refused 10334 (fun () -> Engine.aggregate_encoded db c [ group Null greatest ]))
