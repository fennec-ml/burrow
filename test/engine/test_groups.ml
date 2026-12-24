(* What stands before a $group is computed where the documents lie, what comes behind it is done with the groups where they are, and what comes out of it is
   written there. That is seen by nobody: over a collection, a view and a time series it is what the stages give one after the other, as values and as bytes. *)
open Support

let n = 4000
let doc k =
  d [ ("_id", i k); ("t", Date (Int64.of_int (1000 * k))); ("m", i (k mod 3)); ("a", i (k * 7919 mod 1201)); ("b", Float (float_of_int (k mod 97) /. 4.)) ]

let docs = List.init n doc
let stage name v = d [ (name, v) ]
let group id outputs = stage "$group" (d (("_id", id) :: outputs))
let sum v = d [ ("$sum", v) ]
let by_a = group (s "$a") [ ("n", sum (i 1)); ("b", sum (s "$b")); ("last", d [ ("$last", s "$m") ]) ]
let all_by id =
  let set v = d [ ("$addToSet", v) ] in
  group id [ ("all", d [ ("$push", s "$b") ]); ("each", set (s "$b")); ("two", set (d [ ("a", s "$m"); ("b", s "$b") ])); ("last", d [ ("$last", s "$a") ]) ]

let sort fields = stage "$sort" (d fields) and limit k = stage "$limit" (i k) and match_ q = stage "$match" (d q) and count = stage "$count" (s "n")
let above k = match_ [ ("b", d [ ("$gt", i k) ]) ]

let behind =
  [ []; [ sort [ ("b", down); ("_id", up) ]; limit 10 ]; [ above 40 ]; [ above 40; count ]; [ count ]; [ sort [ ("b", up) ]; stage "$skip" (i 100); count ];
    [ group (s "$last") [ ("n", sum (s "$n")); ("groups", sum (i 1)) ]; sort [ ("_id", up) ] ];
    [ limit 700; stage "$set" (d [ ("x", sum (l [ s "$b"; i 1 ])) ]) ];
    [ above 20; sort [ ("n", down); ("_id", down) ]; stage "$project" (d [ ("n", i 1) ]) ];
    [ sort [ ("b", up) ]; group Null [ ("first", d [ ("$first", s "$_id") ]) ] ] ]

(* with all that one of three groups, or of 1201, has gathered *)
let gathered =
  let first = d [ ("$arrayElemAt", l [ s "$all"; i 0 ]) ] and size name = d [ ("$size", s ("$" ^ name)) ] in
  let behind =
    [ []; [ match_ [ ("each", i 7) ]; count ]; [ sort [ ("all", up); ("_id", up) ]; limit 5 ];
      [ stage "$unwind" (s "$two"); group (s "$two.a") [ ("n", sum (i 1)) ]; sort [ ("_id", up) ] ];
      [ stage "$project" (d [ ("n", size "all"); ("each", size "each"); ("first", first) ]) ];
      [ group (size "each") [ ("n", sum (size "all")); ("any", d [ ("$max", s "$all") ]) ] ];
      [ match_ [ ("$expr", d [ ("$gt", l [ size "all"; size "each" ]) ]) ]; group Null [ ("n", sum (size "two")) ] ] ]
  in
  List.concat_map (fun id -> List.map (List.cons (all_by id)) behind) [ s "$m"; s "$a" ]

(* a group by the bounds between which something lies, and in their order *)
let bucket ?default bounds outputs =
  let default = Option.to_list (Option.map (fun v -> ("default", v)) default) in
  stage "$bucket" (d ([ ("groupBy", s "$b"); ("boundaries", l bounds) ] @ default @ [ ("output", d (("n", sum (i 1)) :: outputs)) ]))

let buckets =
  [ [ bucket [ i (-1); i 5; Float 7.75; i 20; i 100 ] [ ("a", sum (s "$a")) ] ]; [ bucket ~default:(s "x") [ i 5; i 7 ] []; limit 1 ];
    [ bucket ~default:Null [ i 5; i 7; i 9; i 11 ] [ ("m", d [ ("$max", s "$a") ]) ]; sort [ ("n", down); ("_id", up) ]; limit 2 ] ]

(* that C does, that it asks OCaml about for some of them, and that it leaves alone *)
let twice = d [ ("$multiply", l [ s "$b"; i 2 ]) ]
let expr op a b = ("$expr", d [ (op, l [ a; b ]) ])
let before =
  [ []; [ match_ [ expr "$lt" (s "$b") (d [ ("$mod", l [ s "$a"; i 25 ]) ]) ] ];
    [ match_ [ ("b", d [ ("$gt", i 3) ]); expr "$ne" (d [ ("$toInt", s "$b") ]) (s "$m") ]; stage "$set" (d [ ("b", twice) ]) ];
    [ stage "$set" (d [ ("b", twice); ("x", s "$a") ]); match_ [ expr "$lt" (s "$x") (s "$b") ] ];
    [ stage "$project"
        (d [ ("a", d [ ("$mod", l [ s "$a"; i 50 ]) ]);
             ("b", d [ ("$cond", l [ d [ ("$gt", l [ s "$b"; i 20 ]) ]; twice; d [ ("$strLenCP", d [ ("$toString", s "$a") ]) ] ]) ]) ]) ];
    [ stage "$unset" (s "m"); stage "$set" (d [ ("b", d [ ("$toInt", s "$b") ]) ]) ];
    [ stage "$set" (d [ ("x", twice) ]); stage "$match" (d [ ("x", d [ ("$gt", i 10); ("$ne", i 14) ]); ("a", d [ ("$lt", i 200) ]) ]) ];
    [ stage "$set" (d [ ("x", d [ ("y", twice) ]) ]);
      stage "$match" (d [ ("$or", l [ d [ ("x.y", i 16) ]; d [ ("x.y", d [ ("$mod", l [ i 5; i 1 ]) ]) ] ]) ]) ] ]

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
          let same stages =
            let what = Printf.sprintf "%s: %s" (Engine.name c) (Bson.to_string (l stages)) in
            let expected = Query.Aggregate.(run (compile stages) (List.to_seq docs)) and stages = if q = [] then stages else match_ q :: stages in
            check_docs what expected (Engine.aggregate db c stages);
            check (what ^ ", as bytes") (List.map Codec.encode expected = Engine.aggregate_encoded db c stages)
          in
          let each before = List.map (fun behind -> before @ (by_a :: behind)) behind @ List.map (List.append before) ([ count ] :: (buckets @ gathered)) in
          List.iter (fun before -> List.iter same (each before)) before)
        [ (c, []); (c, some); (view, []); (view, [ ("m", i 2) ]); (series, []); (series, some) ])

(* It takes longer to begin a calculation in C than to go from one to the next, and which of both it is nobody sees. *)
let%test_unit "few documents, or some more" =
  let few = !Reader.few in
  Fun.protect ~finally:(fun () -> Reader.few := few) @@ fun () ->
  with_db (fun db ->
      let named ?kind name = let c = Engine.collection db name in Engine.create_collection db c ?kind (); c in
      let c = named "t" and series = named ~kind:(Kind.series ~meta:"m" "t") "series" in
      index db c [ ("m", up) ];
      List.iter (fun c -> ignore (Engine.insert_many db c (take 60 docs))) [ c; series ];
      let large = List.init 3 (fun k -> d [ ("_id", i (1000 + k)); ("m", i 7); ("a", i k); ("b", i k); ("s", s (String.make 5000 's')) ]) in
      ignore (Engine.insert_many db c large);
      let below k = [ ("_id", d [ ("$lt", i k) ]) ] and some = d [ ("$in", l [ i 0; i 2 ]) ] in
      let of_text = ("b", d [ ("$regex", s "x") ]) in
      let either = [ ("$or", l [ d (below 4); d [ of_text ] ]) ] and with_test = ("a", d [ ("$lt", i 300) ]) :: below 30 in
      let computed = expr "$lt" (s "$b") (s "$_id") :: below 40 in
      let asked = [ [ ("_id", i 5) ]; [ ("_id", i 99) ]; [ ("m", i 7) ]; [ ("m", some) ]; with_test; either; computed; [ List.hd computed ] ] in
      let looked effort = List.map (fun (look : Effort.look) -> look.matched) (Effort.looks effort) in
      let ask few f = Reader.few := few; let effort = Effort.make () in let found = f effort in (found, looked effort) in
      let same what f =
        let expected, matched = ask 0 f in
        List.iter (fun few -> let found, its = ask few f in check_docs what expected found; check (what ^ ", as many of them") (its = matched)) [ 1; 8; 50 ]
      in
      List.iter
        (fun c ->
          List.iter
            (fun q ->
              let what = Engine.name c ^ " " ^ Bson.to_string (d q) in
              List.iter (fun behind -> same what (fun effort -> Engine.aggregate db ~effort c (match_ q :: by_a :: behind))) behind;
              List.iter (fun before -> same what (fun effort -> Engine.aggregate db ~effort c ((match_ q :: before) @ [ by_a; count ]))) before;
              List.iter (fun before -> same what (fun effort -> Engine.aggregate db ~effort c ((match_ q :: before) @ [ count ]))) before;
              same what (fun effort -> Engine.aggregate db ~effort c [ match_ q; sort [ ("b", down) ]; limit 4; by_a ]);
              same what (fun effort -> Engine.distinct db ~effort c "b" (d q)))
            (List.init 12 below @ asked))
        [ c; series ])

let%test_unit "each stage has its documents counted, if somebody asks for that" =
  with_docs docs (fun db c ->
      let all_counted stages =
        let effort = Effort.make ~stages:true () in
        ignore (Engine.aggregate db ~effort c stages);
        (List.map (fun (look : Effort.look) -> look.matched) (Effort.looks effort), List.map snd (Effort.stages effort))
      in
      let counted before ~stages =
        let effort = Effort.make ~stages () in
        ignore (Engine.aggregate db ~effort c (before @ [ by_a; above 40; sort [ ("b", down) ]; limit 5 ]));
        List.map snd (Effort.stages effort)
      in
      let above before = List.length (Engine.aggregate db c (before @ [ by_a; above 40 ])) in
      let groups before = List.length (Engine.aggregate db c (before @ [ by_a ])) in
      let all what expected got = check_eq what ~show:(fun l -> String.concat " " (List.map string_of_int l)) ~expected ~got in
      (* the order hands on no more than are wanted *)
      all "all of them" [ n; 1201; above []; 5 ] (counted [] ~stages:true);
      check "or none" (List.for_all (fun k -> k = 0 || k = n) (counted [] ~stages:false));
      let some = [ stage "$set" (d [ ("x", twice) ]); stage "$match" (d [ ("$expr", d [ ("$gt", l [ s "$x"; i 20 ]) ]) ]) ] in
      let passing = List.length (Engine.find db c (d [ ("b", d [ ("$gt", i 10) ]) ])) in
      all "also before a group" [ n; n; passing; groups some; above some; 5 ] (counted some ~stages:true);
      let looks, stages = all_counted (some @ [ count ]) in
      all "and before a number of documents" [ n; n; passing ] stages;
      all "all were looked for" [ n ] looks;
      (* who does not meet what the first condition computes is none of those that were found *)
      let first = match_ [ ("a", d [ ("$gte", i 0) ]); expr "$gt" twice (i 20) ] in
      let looks, stages = all_counted [ first; by_a ] in
      all "those that get through the first condition" [ passing ] stages;
      all "are those that it has found" [ passing ] looks)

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
