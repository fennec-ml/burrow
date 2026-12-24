(* Each part of a [$facet] can go its own way to its documents, and those that are left share one. They find the same as if every document went to all of them. *)
open Support

let pick l = List.nth l (Random.int (List.length l))
let stage name v = d [ (name, v) ]
let sum v = stage "$sum" v
let by_id = stage "$sort" (d [ ("_id", up) ])
let facet parts = stage "$facet" (d (List.map (fun (name, stages) -> (name, l stages)) parts))
let run docs stages = Query.Aggregate.run (Query.Aggregate.compile stages) (List.to_seq docs)

let document k =
  let some name v = if Random.int 12 = 0 then [] else [ (name, v) ] in
  let price () : Bson.t = pick [ Bson.Int (Random.int 90); Float (float_of_int (Random.int 900) /. 8.); Int64 (Int64.of_int (Random.int 90)); Null; Decimal128 "12.50"; s "?" ] in
  d ([ ("_id", i k); ("t", Bson.Date (Int64.of_int (k * 60_000))); ("shop", i (Random.int 6)) ]
     @ some "price" (price ()) @ some "count" (i (Random.int 9)) @ some "name" (s (pick [ "ada"; "Ada"; "bob"; "a long name that is not like the others" ]))
     @ some "tags" (l (List.init (Random.int 3) (fun _ -> s (pick [ "new"; "old"; "red" ])))) @ some "at" (d [ ("x", i (Random.int 40)) ]))

let condition () =
  pick
    [ ("shop", i (Random.int 6)); ("shop", d [ ("$in", l [ i 1; i 4 ]) ]); ("count", d [ ("$gte", i (Random.int 9)) ]); ("name", s "ada"); ("price", d [ ("$gt", i 40) ]);
      ("at.x", d [ ("$lt", i 3) ]); ("tags", s "red"); ("$expr", d [ ("$gt", l [ s "$price"; s "$count" ]) ]) ]

let conditions n = stage "$match" (d (List.sort_uniq (fun (a, _) (b, _) -> compare a b) (List.init n (fun _ -> condition ()))))
let page () = [ stage "$skip" (i (Random.int 40)); stage "$limit" (i (1 + Random.int 20)) ]
let shown = stage "$project" (d [ ("price", up); ("at.x", up) ])

(* what does not mind in which order the documents come *)
let part () =
  match Random.int 12 with
  | 0 | 1 -> [ stage "$count" (s "n") ]
  | 2 -> [ stage "$sortByCount" (s (pick [ "$shop"; "$name"; "$at.x" ])); by_id ]
  | 3 ->
    let many = sum (d [ ("$cond", l [ d [ ("$gt", l [ s "$count"; i 4 ]) ]; i 1; i 0 ]) ]) in
    [ stage "$group" (d [ ("_id", Bson.Null); ("many", many); ("most", stage "$max" (s "$price")); ("all", sum (s "$count")) ]) ]
  | 4 ->
    let bounds = l [ i 0; i 10; i 40; i 1000 ] in
    [ stage "$bucket" (d [ ("groupBy", s "$price"); ("boundaries", bounds); ("default", s "none") ]) ]
  | 5 -> [ conditions 1; stage "$count" (s "n") ]
  | 6 -> (stage "$sort" (d [ (pick [ "price"; "count"; "at.x" ], pick [ up; down ]); ("_id", pick [ up; down ]) ]) :: page ()) @ pick [ []; [ shown ] ]
  | 7 -> (conditions 1 :: stage "$sort" (d [ ("price", down); ("_id", up) ]) :: page ()) @ [ shown ]
  | 8 -> [ stage "$unwind" (s "$tags"); stage "$group" (d [ ("_id", s "$tags"); ("n", sum (i 1)) ]); by_id ]
  | 9 -> [ conditions 1; stage "$group" (d [ ("_id", s "$shop"); ("n", sum (i 1)) ]); stage "$sort" (d [ ("n", down); ("_id", up) ]); stage "$limit" (i 3) ]
  | 10 -> [ stage "$sort" (d [ ("price", up); ("_id", up) ]); stage "$group" (d [ ("_id", s "$shop"); ("first", stage "$first" (s "$_id")) ]); by_id ]
  | _ -> [ by_id; stage "$group" (d [ ("_id", s "$name"); ("all", stage "$push" (s "$_id")) ]); by_id ]

let part_in_order () =
  match Random.int 5 with
  | 0 | 1 -> page ()
  | 2 -> [ stage "$group" (d [ ("_id", s "$shop"); ("first", stage "$first" (s "$_id")); ("last", stage "$last" (s "$price")) ]); by_id ]
  | 3 -> conditions 1 :: page ()
  | _ -> [ stage "$limit" (i 30); stage "$count" (s "n") ]

let question () =
  let in_order = Random.int 3 = 0 in
  let front = match Random.int 6 with 0 -> [] | 1 -> [ conditions 2 ] | _ -> [ conditions 1 ] in
  let order = if in_order then [ stage "$sort" (d [ (pick [ "price"; "count" ], pick [ up; down ]); ("_id", up) ]) ] else [] in
  let cut = if in_order && Random.int 4 = 0 then [ stage "$skip" (i 10); stage "$limit" (i 400) ] else [] in
  let change = if Random.int 5 = 0 then [ stage "$set" (d [ ("twice", d [ ("$multiply", l [ s "$count"; i 2 ]) ]) ]) ] else [] in
  let parts = List.init (1 + Random.int 5) (fun k -> (Printf.sprintf "p%d" k, if in_order && Random.bool () then part_in_order () else part ())) in
  let behind = if Random.int 4 = 0 then [ stage "$project" (d [ ("p0", stage "$size" (s "$p0")) ]) ] else [] in
  front @ order @ cut @ change @ [ facet parts ] @ behind

type ways = { mutable alone : int; mutable of_columns : int; mutable at_once : int }

(* how the parts came to their documents: each look is another way *)
let tell ways effort =
  let looks = Effort.looks effort in
  if List.compare_length_with looks 1 > 0 then ways.alone <- ways.alone + 1 else ways.at_once <- ways.at_once + 1;
  if List.exists Test_column_way.is_of_columns looks then ways.of_columns <- ways.of_columns + 1

let ask ?(rounds = 150) ways db c docs =
  for round = 1 to rounds do
    let stages = question () in
    let expected = try Ok (run docs stages) with Refused.Refused (n, _) -> Error n in
    Reader.few := pick [ 0; 8 ];
    let effort = Effort.make ~stages:(round mod 5 = 0) () in
    let got = Fun.protect ~finally:(fun () -> Reader.few := 0) (fun () -> try Ok (Engine.aggregate db ~effort c stages) with Refused.Refused (n, _) -> Error n) in
    let show = function Ok docs -> show_docs docs | Error n -> Printf.sprintf "refused with %d" n in
    check_eq (Bson.to_string (l stages)) ~show ~equal:(Result.equal ~ok:(List.equal Bson.same) ~error:Int.equal) ~expected ~got;
    tell ways effort
  done

let%test_unit "the same as if every document went to all parts" =
  Random.init 41;
  let docs = List.init 2500 document in
  let ways = { alone = 0; of_columns = 0; at_once = 0 } in
  with_docs docs (fun db c ->
      ask ways db c docs ~rounds:60;
      check "without an index there is one way" (ways.of_columns = 0);
      List.iter (index db c) [ [ ("shop", up); ("price", down) ]; [ ("count", up) ]; [ ("at.x", up) ]; [ ("price", up); ("_id", up) ] ];
      ask ways db c docs;
      Test_column_way.columns db c [ "shop"; "price"; "count"; "name"; "at.x" ];
      ask ways db c docs);
  let told = Printf.sprintf "%d on several ways, %d on one, %d by columns" ways.alone ways.at_once ways.of_columns in
  check told (ways.alone > 80 && ways.at_once > 80 && ways.of_columns > 60)

let%test_unit "the same of a time series" =
  Random.init 42;
  with_db (fun db ->
      let c = Engine.collection db "t" in
      Engine.create_collection db c ~kind:(Kind.series ~meta:"shop" "t") ();
      ignore (Engine.insert_many db c (List.init 1500 document));
      (* it has their fields in an order of its own *)
      ask { alone = 0; of_columns = 0; at_once = 0 } db c (Engine.find db c all) ~rounds:60)

(* Without a sort it is the engine that says in which order they come, but it is one for all parts. *)
let%test_unit "what is the end of one part is the beginning of another" =
  Random.init 43;
  let docs = List.init 2000 document in
  with_docs docs (fun db c ->
      List.iter (index db c) [ [ ("shop", up); ("price", down) ]; [ ("count", up) ] ];
      Test_column_way.columns db c [ "shop"; "price"; "count" ];
      let split sort =
        let conditions = [ ("count", d [ ("$gte", i 5) ]); ("shop", d [ ("$lt", i 4) ]) ] in
        let parts = [ ("a", [ stage "$limit" (i 70) ]); ("n", [ stage "$count" (s "n") ]); ("b", [ stage "$skip" (i 70) ]) ] in
        let found = Engine.aggregate db c ([ stage "$match" (d conditions) ] @ sort @ [ facet parts ]) in
        let of_ name = match Bson.get (List.hd found) name with Some (Array docs) -> docs | _ -> fail name in
        let all = of_ "a" @ of_ "b" and expected = expected docs conditions in
        check_docs "all of them, and each once" (List.sort Bson.compare expected) (List.sort Bson.compare all);
        check_docs "their number" [ d [ ("n", i (List.length expected)) ] ] (of_ "n")
      in
      split [];
      split [ stage "$sort" (d [ ("shop", up) ]) ];
      split [ stage "$sort" (d [ ("name", up) ]) ])

let%test_unit "two arrays cannot be sorted, whoever asks" =
  let docs = List.init 40 (fun k -> d [ ("_id", i k); ("a", l [ i k; i 2 ]); ("b", l [ i 1; i k ]) ]) in
  with_docs docs (fun db c ->
      let sort = stage "$sort" (d [ ("a", up); ("b", up) ]) in
      let ask parts = refused 2 (fun () -> Engine.aggregate db c [ sort; facet parts ]) in
      ask [ ("n", [ stage "$count" (s "n") ]) ];
      ask [ ("n", [ stage "$count" (s "n") ]); ("some", [ stage "$limit" (i 3) ]) ];
      refused 2 (fun () -> Engine.aggregate db c [ facet [ ("n", [ stage "$count" (s "n") ]); ("some", [ sort; stage "$limit" (i 3) ]) ] ]))

(* This is on purpose. What a part of its own asks for is one question with the condition in front, and there what is simple is asked first, as of two [$match]
   one behind the other: so nobody tells of a document for which an expression fails if the other condition leaves it out. Who needs all of them does. *)
let%test_unit "a part of its own answers as two conditions one behind the other" =
  let docs = List.init 2000 (fun k -> d [ ("_id", i k); ("kind", i (k mod 50)); ("a", if k = 700 then s "none" else i (-k)) ]) in
  with_docs docs (fun db c ->
      index db c [ ("kind", up) ];
      let far = stage "$match" (d [ ("$expr", d [ ("$gt", l [ stage "$abs" (s "$a"); i 1000 ]) ]) ]) and total = [ stage "$count" (s "n") ] in
      let of_one = stage "$match" (d [ ("kind", i 3) ]) :: total in
      check_docs "one behind the other" [ d [ ("n", i 20) ] ] (Engine.aggregate db c (far :: of_one));
      check_docs "a part" [ d [ ("one", l [ d [ ("n", i 20) ] ]) ] ] (Engine.aggregate db c [ far; facet [ ("one", of_one) ] ]);
      refused 28765 (fun () -> Engine.aggregate db c [ far; facet [ ("one", of_one); ("all", total) ] ]))

let%test_unit "what a stage in front makes up it makes up once" =
  let docs = List.init 1500 (fun k -> d [ ("_id", i k); ("a", i (k mod 7)) ]) in
  with_docs docs (fun db c ->
      let total = [ stage "$group" (d [ ("_id", Bson.Null); ("all", sum (s "$r")) ]) ] and last = [ stage "$sort" (d [ ("r", up) ]); stage "$limit" (i 5) ] in
      match Engine.aggregate db c [ stage "$set" (d [ ("r", stage "$rand" (d [])) ]); facet [ ("a", total); ("b", total); ("c", last); ("d", last) ] ] with
      | [ Document [ (_, a); (_, b); (_, c); (_, d) ] ] -> check "the same for all parts" (Bson.same a b && Bson.same c d)
      | _ -> fail "one document")

let%test_unit "some of the documents by chance are the same for all parts" =
  let docs = List.init 3000 (fun k -> d [ ("_id", i k); ("price", i (k mod 97)) ]) in
  with_docs docs (fun db c ->
      index db c [ ("price", up); ("_id", up) ];
      let first = [ stage "$sort" (d [ ("price", up); ("_id", up) ]); stage "$limit" (i 5) ] and ids = [ stage "$group" (d [ ("_id", Bson.Null); ("ids", stage "$push" (s "$_id")) ]) ] in
      for _ = 1 to 10 do
        match Engine.aggregate db c [ stage "$match" (stage "$sampleRate" (Bson.Float 0.5)); facet [ ("n", [ stage "$count" (s "n") ]); ("first", first); ("ids", ids) ] ] with
        | [ Document [ ("n", Array [ n ]); ("first", Array first); ("ids", Array [ found ]) ] ] ->
          let all = match Bson.get found "ids" with Some (Array ids) -> ids | _ -> fail "ids" in
          let is_there doc = List.exists (Bson.same (Option.get (Bson.get doc "_id"))) all in
          check "as many as are counted" (Bson.same n (d [ ("n", i (List.length all)) ]));
          check "and the first ones are among them" (List.length first = 5 && List.for_all is_there first)
        | _ -> fail "one document"
      done)

(* a mongod shows the first one of the order that is asked for *)
let%test_unit "of several spellings the first one is shown" =
  let docs = List.init 600 (fun k -> d [ ("_id", i k); ("name", s (List.nth [ "ada"; "Ada"; "ADA" ] (k mod 3))) ]) in
  let vars = Test_column_way.any_case () in
  with_docs docs (fun db c ->
      Test_column_way.columns db c [ "name" ];
      let by_name = [ stage "$group" (d [ ("_id", s "$name"); ("n", sum (i 1)) ]) ] and names = [ stage "$group" (d [ ("_id", Bson.Null); ("names", stage "$addToSet" (s "$name")) ]) ] in
      let ask dir = Engine.aggregate db c ~vars [ stage "$sort" (d [ ("_id", dir) ]); facet [ ("by_name", by_name); ("names", names); ("n", [ stage "$count" (s "n") ]) ] ] in
      let shown name = [ d [ ("by_name", l [ d [ ("_id", s name); ("n", i 600) ] ]); ("names", l [ d [ ("_id", Bson.Null); ("names", l [ s name ]) ] ]); ("n", l [ d [ ("n", i 600) ] ]) ] ] in
      check_docs "the first one" (shown "ada") (ask up);
      check_docs "the last one" (shown "ADA") (ask down))

(* Of each way to the documents: what it goes by, how often it was taken, and how many documents were looked at on it. *)
let ways db c stages =
  let effort = Effort.make () in
  ignore (Engine.aggregate db ~effort c stages);
  let by (scan : _ Query.Plan.scan) = match scan.source with Records -> "records" | Entries (i : Query.Plan.about) -> i.spec.name in
  let tell (look : Effort.look) = Printf.sprintf "%s, %d, %d" (String.concat "+" (List.map by look.plan.scans)) look.times look.documents in
  List.map tell (Effort.looks effort)

let%test_unit "a part goes its own way where that takes less" =
  let docs = List.init 4000 (fun k -> d [ ("_id", i k); ("shop", i (k mod 40)); ("price", i (k * 7 mod 1000)); ("kind", i (k mod 5)); ("name", s "x") ]) in
  with_docs docs (fun db c ->
      let are what ?(front = []) parts expected = check_eq what ~show:(String.concat " | ") ~expected ~got:(ways db c (front @ [ facet parts ])) in
      let by name = [ stage "$group" (d [ ("_id", s name); ("n", sum (i 1)); ("all", sum (s "$price")) ]) ] and total = [ stage "$count" (s "n") ] in
      let groups = [ ("total", total); ("kinds", by "$kind"); ("shops", by "$shop"); ("names", by "$name") ] in
      let cheap = [ stage "$sort" (d [ ("price", up); ("_id", up) ]); stage "$limit" (i 3) ] in
      are "what all of them read is read once" groups [ "records, 1, 4000" ];
      index db c [ ("shop", up) ];
      index db c [ ("price", up); ("_id", up) ];
      let shops = [ stage "$match" (d [ ("shop", d [ ("$lt", i 8) ]) ]) ] and few = [ stage "$match" (d [ ("price", i 7) ]); stage "$count" (s "n") ] in
      are "and those of some shops" ~front:shops groups [ "shop_1, 1, 800" ];
      are "with a condition for one of them" ~front:shops (("few", few) :: groups) [ "shop_1, 1, 800"; "price_1__id_1, 1, 4" ];
      are "an index has the first ones" (("cheap", cheap) :: groups) [ "records, 1, 4000"; "price_1__id_1, 1, 3" ];
      let in_order = [ stage "$sort" (d [ ("price", up); ("_id", up) ]) ] and page = ("page", [ stage "$skip" (i 5); stage "$limit" (i 3) ]) in
      are "also where it is the order of all" ~front:in_order (page :: groups) [ "records, 1, 4000"; "price_1__id_1, 1, 3" ];
      are "two pages have to see the same order" ~front:in_order (page :: ("first", [ stage "$limit" (i 5) ]) :: groups) [ "records, 1, 4000" ];
      are "a page and how many there are" ~front:in_order [ page; ("total", total) ] [ "price_1__id_1, 1, 3" ];
      index db c [ ("kind", up); ("price", up) ];
      let of_kind = [ stage "$match" (d [ ("kind", i 2) ]) ] and low = ("low", stage "$match" (d [ ("price", d [ ("$lt", i 50) ]) ]) :: by "$name") in
      are "what is asked of all of them helps one" ~front:of_kind (low :: groups) [ "kind_1_price_1, 2, 840" ];
      Test_column_way.columns db c [ "shop"; "price"; "kind" ];
      are "and columns the others, but for what they lack" (("cheap", cheap) :: groups) [ "price_1__id_1, 1, 3"; "columns, 2, 0"; "records, 1, 4000" ])
