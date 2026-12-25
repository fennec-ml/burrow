(* What is asked of a field that a stage has given another name is asked of that field before the stage. So an index is of use behind a view that has names
   of its own, and of all groups only those are made that somebody wants. No answer changes by it. *)
open Support

let stage name spec = d [ (name, spec) ]
let match_ q = stage "$match" (d q)
let show_look (docs, keys, documents) = Printf.sprintf "%d docs, %d keys, %d documents" docs keys documents

let%test_unit "through an index" =
  let docs = List.init 600 (fun k -> d [ ("_id", i k); ("shop", i (k mod 100)); ("o", d [ ("x", i (k mod 50)) ]); ("cents", i k) ]) in
  with_docs docs (fun db c ->
      List.iter (fun name -> index db c [ (name, up) ]) [ "shop"; "o.x" ];
      let view name stages = let v = Engine.collection db name in Engine.create_collection db v ~kind:(Kind.view ~on:"t" stages) (); v in
      let orders = view "orders" [ stage "$project" (d [ ("customer", s "$shop"); ("from", s "$o"); ("cents", i 1) ]) ] in
      let sums = view "sums" [ stage "$group" (d [ ("_id", s "$shop"); ("cents", d [ ("$sum", s "$cents") ]) ]) ] in
      let two = d [ ("shop", s "$shop"); ("x", s "$o.x") ] in
      let by_two = view "by_two" [ stage "$group" (d [ ("_id", two); ("n", d [ ("$sum", i 1) ]) ]); stage "$sort" (d [ ("_id", up) ]) ] in
      let is what (n, looks) ask =
        let docs, keys, documents = looking ask in
        check_eq what ~show:show_look ~expected:(n, looks, looks) ~got:(List.length docs, keys, documents);
        docs
      in
      let found c q = fun effort -> Engine.find db ~effort c (d q) and all c stages = fun effort -> Engine.aggregate db ~effort c stages in
      ignore (is "the orders of a customer" (6, 6) (found orders [ ("customer", i 7) ]));
      ignore (is "from where" (12, 12) (found orders [ ("from.x", i 7) ]));
      check_docs "one sum" [ d [ ("_id", i 7); ("cents", i (6 * 7 + 1500)) ] ] (is "of one" (1, 6) (found sums [ ("_id", i 7) ]));
      ignore (is "of some" (3, 18) (found sums [ ("_id", d [ ("$in", l [ i 7; i 8; i 9 ]) ]) ]));
      ignore (is "only large ones" (0, 6) (found sums [ ("_id", i 7); ("cents", d [ ("$gt", i 5000) ]) ]));
      ignore (is "a part of what they are grouped by" (1, 6) (found by_two [ ("_id.shop", i 7) ]));
      let same = stage "$set" (d [ ("shop", s "$shop"); ("share", d [ ("$divide", l [ i 1; d [ ("$subtract", l [ s "$shop"; i 8 ]) ] ]) ]) ]) in
      ignore (is "nobody comes to a mistake that would be there without it" (6, 6) (all c [ same; stage "$unset" (s "o"); match_ [ ("shop", i 7) ] ]));
      check "how many" (Engine.count db orders (d [ ("customer", i 7) ]) = 6))

(* ---- by chance --------------------------------------------------------------------------------------------------- *)

let pick l = List.nth l (Random.int (List.length l))
let like pattern : Bson.t = Regex { pattern; options = "" }

let rec value depth : Bson.t =
  match Random.int (if depth = 0 then 8 else 12) with
  | 0 -> Null
  | 1 -> Int 1
  | 2 -> Float 1.
  | 3 -> Int64 2L
  | 4 -> s (pick [ "x"; "X"; "y" ])
  | 5 -> Decimal128 (pick [ "1"; "1.0"; "2.50" ])
  | 6 -> Float (pick [ 0.; -0.; Float.nan ])
  | 7 -> Bool true
  | 8 | 9 -> l (List.init (Random.int 3) (fun _ -> value (depth - 1)))
  | _ -> some_of [ "t"; "0"; "x" ] (depth - 1)

and some_of names depth = d (List.filter_map (fun name -> if Random.int 4 = 0 then None else Some (name, value depth)) names)

let another_name () =
  let field () = s (pick [ "$a"; "$a"; "$b"; "$o"; "$n"; "$_id"; "$a.t"; "$a.0"; "$o.x" ]) in
  let also = [ ("n", d [ ("$sum", i 1) ]); ("a", d [ ("$max", field ()) ]); ("b", d [ ("$sum", s "$_id") ]) ] in
  match Random.int 9 with
  | 0 -> stage "$set" (d [ ("a", field ()); ("b", field ()) ])
  | 1 -> stage (pick [ "$set"; "$addFields" ]) (d [ (pick [ "n"; "a"; "o.x"; "_id" ], field ()) ])
  | 2 -> stage "$project" (d [ ("n", field ()); (pick [ "a"; "b"; "o" ], pick [ i 1; field () ]) ])
  | 3 -> stage "$project" (d [ ("_id", field ()); ("o", pick [ field (); d [ ("x", field ()) ] ]) ])
  | 4 | 5 -> stage "$group" (d (("_id", field ()) :: also))
  | 6 -> stage "$group" (d (("_id", d [ ("x", field ()) ]) :: also))
  | 7 -> stage "$group" (d (("_id", d [ ("x", field ()); ("t", pick [ field (); d [ ("$type", field ()) ] ]) ]) :: also))
  | _ -> stage "$sortByCount" (field ())

let rec condition depth =
  let path () =
    pick [ "n"; "a"; "a"; "b"; "o"; "_id"; "_id"; "_id"; "_id.x"; "_id.x"; "_id.t"; "_id.x.t"; "a.t"; "n.t"; "n.0"; "a.0"; "_id.0"; "o.x"; "n.0.t" ]
  in
  let one () = value 1 in
  match Random.int (if depth = 0 then 11 else 14) with
  | 0 | 1 | 2 -> d [ (path (), one ()) ]
  | 3 | 4 -> d [ (path (), d [ (pick [ "$eq"; "$gt"; "$lte"; "$ne"; "$gte"; "$lt" ], one ()) ]) ]
  | 5 -> d [ (path (), d [ ("$exists", Bson.bool (Random.bool ())) ]) ]
  | 6 -> d [ (path (), d [ (pick [ "$in"; "$nin" ], l [ one (); pick [ one (); like "x" ] ]) ]) ]
  | 7 -> d [ (path (), pick [ d [ ("$size", i 1) ]; d [ ("$type", s (pick [ "array"; "int"; "null"; "double" ])) ]; like "X"; Null ]) ]
  | 8 -> d [ (path (), d [ ("$not", pick [ d [ (pick [ "$gt"; "$lte" ], one ()) ]; like "x" ]) ]) ]
  | 9 -> d [ ("$expr", d [ (pick [ "$eq"; "$gt"; "$lte" ], l [ s ("$" ^ path ()); d [ ("$literal", one ()) ] ]) ]) ]
  | 10 -> d [ (path (), d [ ("$gte", one ()); ("$lte", one ()) ]); ("n", d [ ("$ne", one ()) ]) ]
  | _ -> d [ (pick [ "$and"; "$or"; "$nor" ], l (List.init (1 + Random.int 2) (fun _ -> condition (depth - 1)))) ]

(* Each stage by itself has nothing to go before. Where one fails, that can be for a document that nobody wants. Which of several equal keys a group shows,
   and in which order they come, is that of the documents, and an index has another one. *)
let%test_unit "the answer stays" =
  Random.init 8;
  let key (vars : Query.Vars.t) doc = Query.(Key_codec.encode (Collation.value vars.collation doc)) in
  let in_order vars docs = List.sort compare (List.map (key vars) docs) in
  let before = ref 0 and found = ref 0 in
  with_db (fun db ->
      let by_letters = Query.Vars.none and by_words = Query.Vars.make ~collation:(d [ ("locale", s "en"); ("strength", i 2) ]) [] in
      for round = 1 to 60 do
        let docs = List.init 12 (fun k -> d (("_id", i k) :: Bson.fields (some_of [ "a"; "b"; "o" ] 2))) and vars = pick [ by_letters; by_words ] in
        let c = Engine.collection db (Printf.sprintf "t%d" round) in
        Engine.create_collection db c ?collation:vars.collation ();
        List.iter (fun name -> index db c [ (name, up) ]) [ "a"; "b"; "a.t" ];
        ignore (Engine.insert_many db c docs);
        for _ = 1 to 60 do
          let stages = List.init (1 + Random.int 2) (fun _ -> another_name ()) @ [ stage "$match" (condition 2) ] in
          let what = Printf.sprintf "%s of\n%s" (String.concat ", " (List.map Bson.to_string stages)) (show_docs docs) in
          let compile = Query.Aggregate.compile ~vars in
          let run docs stages = Query.Aggregate.run (compile stages) (List.to_seq docs) in
          match List.fold_left (fun docs stage -> run docs [ stage ]) docs stages with
          | exception Refused.Refused _ -> ()
          | expected ->
            if (fst (Query.Aggregate.split (compile stages))).selector <> all then incr before;
            if expected <> [] then incr found;
            let same_in_order a b = in_order vars a = in_order vars b in
            (* nobody sorts for a group *)
            let any_order = match stages with [ first; _; _ ] -> Bson.get first "$sortByCount" <> None | _ -> false in
            check_eq what ~show:show_docs ~equal:(if any_order then same_in_order else List.equal Bson.same) ~expected ~got:(run docs stages);
            let got = Engine.aggregate db ~vars c stages in
            check_eq (what ^ "\nby an index") ~show:show_docs ~equal:same_in_order ~expected ~got
        done
      done);
  check (Printf.sprintf "%d of them went before, and %d found something" !before !found) (!before > 800 && !found > 1000)
