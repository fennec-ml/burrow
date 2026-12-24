(* A stage that brings documents of another collection asks only for the fields of theirs that the stages behind it look at. Whether
   that is so nobody can tell from what comes out: it is what memory says, which has the documents whole. *)
open Support
module Aggregate = Query.Aggregate

let mine n =
  let k = match n mod 5 with 0 -> [] | 1 -> [ ("k", l [ i (n mod 7); i (n mod 4) ]) ] | _ -> [ ("k", i (n mod 7)) ] in
  d ((("_id", i n) :: k) @ [ ("name", s (Printf.sprintf "m%d" (n mod 3))); ("v", d [ ("x", i (n mod 4)) ]) ])

let other n =
  let part k = d [ ("a", i k); ("b", i (n + k)) ] in
  d
    [ ("_id", i n); ("k", i (n mod 7)); ("next", i ((n * 3) mod 7)); ("name", s (Printf.sprintf "n%d" (n mod 5))); ("v", d [ ("x", i (n mod 6)); ("y", s "why") ]);
      ("tags", l (List.init (n mod 3) (fun k -> s (Printf.sprintf "t%d" k)))); ("parts", l (List.init (n mod 4) part)) ]

let mines = List.init 25 mine
let others = List.init 40 other

(* ---- the stages, with [@] for where the documents are --------------------------------------------------------- *)

let stages =
  [ {|{"$unwind": "$@"}|}; {|{"$unwind": "$@"}|}; {|{"$unwind": {"path": "$@", "preserveNullAndEmptyArrays": true, "includeArrayIndex": "at"}}|};
    {|{"$unwind": "$@.parts"}|}; {|{"$unwind": {"path": "$@.tags", "preserveNullAndEmptyArrays": true}}|};
    {|{"$unwind": {"path": "$k", "includeArrayIndex": "@.at"}}|}; {|{"$match": {"@.v.x": {"$gt": 2}}}|}; {|{"$match": {"@.0.name": "n3"}}|};
    {|{"$match": {"@": {"$size": 6}}}|}; {|{"$match": {"@": {"$ne": []}}}|}; {|{"$match": {"@": {"$elemMatch": {"k": 3, "v.x": 2}}}}|};
    {|{"$match": {"@.tags": {"$exists": true}, "name": "m1"}}|}; {|{"$match": {"$expr": {"$gt": ["$@.name", "n2"]}}}|};
    {|{"$match": {"$or": [{"@.parts.a": 1}, {"name": "m2"}]}}|}; {|{"$match": {"@.next": {"$in": [2, null]}}}|}; {|{"$project": {"n": {"$size": "$@"}}}|};
    {|{"$project": {"@.name": 1}}|}; {|{"$project": {"@.v": 1, "name": 1}}|}; {|{"$project": {"@": {"name": 1, "v": {"x": 1}}}}|};
    {|{"$project": {"@": 0}}|}; {|{"$project": {"@.v": 0}}|}; {|{"$project": {"@.v.x": 0, "name": 0}}|};
    {|{"$project": {"first": {"$arrayElemAt": ["$@", 0]}}}|}; {|{"$project": {"names": "$@.name", "name": 1}}|}; {|{"$project": {"@.extra": "$name"}}|};
    {|{"$project": {"@": 1, "k": 1}}|}; {|{"$project": {"a": "$$ROOT.@.name"}}|}; {|{"$set": {"n": {"$size": ["$@"]}}}|}; {|{"$set": {"@.z": 1}}|};
    {|{"$set": {"@.v": "$@.next"}}|}; {|{"$set": {"@": "$@.tags"}}|}; {|{"$set": {"@": 1}}|}; {|{"$set": {"first": {"$first": "$@.v"}}}|};
    {|{"$set": {"@": {"$map": {"input": "$@", "as": "f", "in": "$$f.name"}}}}|}; {|{"$set": {"v": {"$getField": "@"}}}|};
    {|{"$set": {"s": {"$sortArray": {"input": "$@", "sortBy": {"v.x": 1, "_id": -1}}}}}|};
    {|{"$set": {"some": {"$filter": {"input": "$@", "as": "f", "cond": {"$eq": ["$$f.v.x", 1]}}}}}|}; {|{"$unset": "@"}|}; {|{"$unset": ["@.v"]}|};
    {|{"$unset": ["@.v.x", "name"]}|}; {|{"$group": {"_id": "$@.name", "n": {"$sum": 1}}}|}; {|{"$group": {"_id": "$k", "all": {"$push": "$@"}}}|};
    {|{"$group": {"_id": null, "n": {"$sum": {"$size": "$@"}}}}|}; {|{"$group": {"_id": "$@.k", "xs": {"$push": "$@.v.x"}, "m": {"$max": "$name"}}}|};
    {|{"$group": {"_id": null, "docs": {"$push": "$$ROOT"}}}|};
    {|{"$group": {"_id": "$name", "top": {"$topN": {"n": 2, "sortBy": {"@.v.x": -1, "_id": 1}, "output": "$@.name"}}}}|};
    {|{"$sort": {"@.v.x": 1, "_id": 1}}|}; {|{"$sort": {"@.name": -1, "_id": 1}}|}; {|{"$sort": {"@": 1, "_id": 1}}|}; {|{"$limit": 7}|}; {|{"$skip": 2}|};
    {|{"$replaceRoot": {"newRoot": {"$mergeObjects": [{"$first": "$@"}, {"a": "$name"}]}}}|}; {|{"$replaceWith": "$@"}|}; {|{"$sortByCount": "$@.name"}|};
    {|{"$facet": {"a": [{"$unwind": "$@"}, {"$group": {"_id": "$@.v", "n": {"$sum": 1}}}, {"$sort": {"_id": 1}}], "b": [{"$count": "n"}], "c": [{"$limit": 2}]}}|};
    {|{"$facet": {"a": [{"$project": {"@.next": 1}}], "b": [{"$sortByCount": "$name"}]}}|}; {|{"$bucketAuto": {"groupBy": "$@.v.x", "buckets": 3}}|};
    {|{"$bucket": {"groupBy": {"$size": "$@"}, "boundaries": [0, 1, 5], "default": "many", "output": {"names": {"$push": "$@.name"}}}}|};
    {|{"$setWindowFields": {"partitionBy": "$name", "sortBy": {"_id": 1}, "output": {"c": {"$sum": {"$size": "$@"}, "window": {"documents": ["unbounded", 0]}}}}}|};
    {|{"$setWindowFields": {"partitionBy": "$@.name", "sortBy": {"_id": 1}, "output": {"@.rank": {"$rank": {}}}}}|}; {|{"$unionWith": "others"}|};
    {|{"$lookup": {"from": "others", "localField": "@.next", "foreignField": "k", "as": "more"}}|};
    {|{"$lookup": {"from": "others", "localField": "@.k", "foreignField": "next", "as": "@"}}|};
    {|{"$lookup": {"from": "others", "localField": "@.k", "foreignField": "_id", "as": "@.deeper"}}|};
    {|{"$lookup": {"from": "others", "let": {"names": "$@.name"}, "pipeline": [{"$match": {"$expr": {"$in": ["$name", "$$names"]}}}, {"$count": "n"}], "as": "more"}}|} ]

let joins =
  [ {|{"$lookup": {"from": "others", "localField": "k", "foreignField": "k", "as": "@"}}|};
    {|{"$lookup": {"from": "others", "localField": "v.x", "foreignField": "v.x", "as": "@"}}|};
    {|{"$lookup": {"from": "others", "localField": "k", "foreignField": "k", "pipeline": [{"$project": {"name": 1, "v": 1}}], "as": "@"}}|};
    {|{"$lookup": {"from": "others", "localField": "k", "foreignField": "parts.a", "pipeline": [{"$match": {"v.x": {"$gt": 1}}}, {"$sort": {"next": 1, "_id": 1}}, {"$limit": 2}], "as": "@"}}|};
    {|{"$lookup": {"from": "others", "let": {"x": "$v.x"}, "pipeline": [{"$match": {"$expr": {"$eq": ["$v.x", "$$x"]}, "tags": "t1"}}], "as": "@"}}|};
    {|{"$lookup": {"from": "others", "let": {"x": "$v.x"}, "pipeline": [{"$match": {"$expr": {"$gt": ["$next", "$$x"]}}}, {"$unset": "name"}], "as": "@"}}|};
    {|{"$lookup": {"from": "others", "let": {"x": "$v.x", "k": "$k"}, "pipeline": [{"$match": {"$expr": {"$and": [{"$gte": ["$k", "$$x"]}, {"$lt": ["$k", {"$add": ["$$x", 2]}]}, {"$ne": ["$next", "$$k"]}]}}}], "as": "@"}}|};
    {|{"$lookup": {"from": "others", "let": {"k": "$k", "x": "$v.x"}, "pipeline": [{"$match": {"$expr": {"$in": ["$k", {"$cond": [{"$isArray": "$$k"}, "$$k", ["$$k", "$$x"]]}]}}}, {"$sort": {"next": -1, "_id": 1}}, {"$skip": 1}], "as": "@"}}|};
    {|{"$lookup": {"from": "others", "let": {"k": "$k"}, "pipeline": [{"$match": {"$expr": {"$eq": ["$parts.a", ["$$k"]]}}}], "as": "@"}}|};
    {|{"$lookup": {"from": "others", "let": {"k": "$k"}, "pipeline": [{"$match": {"$or": [{"$expr": {"$eq": ["$k", "$$k"]}}, {"next": 3}], "v.x": {"$lt": 4}}}], "as": "@"}}|};
    {|{"$lookup": {"from": "others", "let": {"k": "$k"}, "pipeline": [{"$match": {"$expr": {"$eq": ["$k", "$$k"]}}}, {"$lookup": {"from": "others", "let": {"n": "$next"}, "pipeline": [{"$match": {"$expr": {"$and": [{"$eq": ["$k", "$$n"]}, {"$gt": ["$v.x", "$$k"]}]}}}, {"$project": {"n": "$$n", "k": "$$k"}}], "as": "more"}}], "as": "@"}}|};
    {|{"$lookup": {"let": {"x": "$v.x"}, "pipeline": [{"$documents": [{"_id": 1, "v": {"x": "$$x"}}, {"_id": 2, "name": "n1"}]}], "as": "@"}}|};
    {|{"$lookup": {"from": "others", "pipeline": [{"$sort": {"name": 1, "_id": 1}}, {"$limit": 3}], "as": "@"}}|};
    {|{"$lookup": {"from": "others", "let": {"x": "$v.x"}, "pipeline": [{"$bucket": {"groupBy": {"$add": ["$next", "$$x"]}, "boundaries": [0, 3, 5, 6], "default": 9}}], "as": "@"}}|};
    {|{"$graphLookup": {"from": "others", "startWith": "$k", "connectFromField": "next", "connectToField": "k", "maxDepth": 1, "depthField": "depth", "as": "@"}}|};
    {|{"$graphLookup": {"from": "others", "startWith": "$v.x", "connectFromField": "v.x", "connectToField": "next", "restrictSearchWithMatch": {"tags": "t0"}, "as": "@"}}|} ]

let parsed ~at text = Ejson.of_string (String.concat at (String.split_on_char '@' text))
let answered f = match f () with docs -> Ok docs | exception Refused.Refused (code, _) -> Error code
let shown = function Ok docs -> show_docs docs | Error code -> Printf.sprintf "refused with %d" code

(* if there are two mistakes in it, which one is met first depends on how many documents are looked for at once *)
let is_same a b = match (a, b) with Error _, Error _ -> true | _ -> shown a = shown b

let in_memory pipeline = Aggregate.run ~host:(Aggregate.among (fun _ -> List.to_seq others)) (Aggregate.compile pipeline) (List.to_seq mines)

let with_both ?(indexes = []) f =
  with_docs mines (fun db c ->
      let its = Engine.collection db "others" in
      ignore (Engine.insert_many db its others);
      List.iter (index db its) indexes;
      f db c)

(* What comes by an index has the order of that one, unless it is told another. *)
let rec in_order : Bson.t -> Bson.t = function
  | Document [ ("$lookup", spec) ] ->
    let stages = List.map in_order (Option.value ~default:[] (Bson.get_list spec "pipeline")) in
    let is_told = List.exists (fun stage -> Bson.get stage "$sort" <> None) stages in
    let pipeline = if is_told then stages else stages @ [ d [ ("$sort", d [ ("_id", up) ]) ] ] in
    d [ ("$lookup", d (List.remove_assoc "pipeline" (Bson.fields spec) @ [ ("pipeline", l pipeline) ])) ]
  | stage -> stage

let%test_unit "whatever is asked of them, it is there" =
  let one_of all = List.nth all (Random.int (List.length all)) in
  let ask ~by_index db c =
    let at = if Random.int 4 = 0 then "in.found" else "found" in
    let join = one_of (if by_index then List.filter (fun join -> Bson.get (Ejson.of_string join) "$graphLookup" = None) joins else joins) in
    let pipeline = List.map (parsed ~at) (join :: List.init (1 + Random.int 4) (fun _ -> one_of stages)) in
    let pipeline = if by_index then List.map in_order pipeline else pipeline in
    let expected = answered (fun () -> in_memory pipeline) and got = answered (fun () -> Engine.aggregate db c pipeline) in
    if not (is_same expected got) then fail (Printf.sprintf "%s\nexpected: %s\ngot:      %s" (show_docs pipeline) (shown expected) (shown got))
  in
  with_both (fun db c -> for _ = 1 to 3000 do ask ~by_index:false db c done);
  with_both ~indexes:[ [ ("k", up) ]; [ ("v.x", up); ("next", down) ]; [ ("parts.a", up) ]; [ ("next", up) ] ] (fun db c -> for _ = 1 to 3000 do ask ~by_index:true db c done)

let%test_unit "each value is looked for once" =
  let reads what expected ?(indexes = []) join =
    with_both ~indexes (fun db c ->
        let effort = Effort.make () in
        ignore (Engine.aggregate db ~effort c [ parsed ~at:"found" join ]);
        let documents name = List.fold_left (fun n (look : Effort.look) -> if look.collection = name then n + look.documents else n) 0 (Effort.looks effort) in
        check_eq what ~show:string_of_int ~expected ~got:(documents "others"))
  in
  let by_x = {|{"$lookup": {"from": "others", "localField": "v.x", "foreignField": "k", "as": "@"}}|}
  and by_variable = {|{"$lookup": {"from": "others", "let": {"x": "$v.x"}, "pipeline": [{"$match": {"$expr": {"$eq": ["$k", "$$x"]}}}], "as": "@"}}|}
  and since = {|{"$lookup": {"from": "others", "let": {"x": "$v.x"}, "pipeline": [{"$match": {"$expr": {"$gt": ["$k", "$$x"]}}}], "as": "@"}}|}
  and same = {|{"$lookup": {"from": "others", "pipeline": [{"$match": {"k": 2}}], "as": "@"}}|} in
  let by_k = [ [ ("k", up) ] ] in
  (* there are four values, six documents for each of the first five of seven and five for the others *)
  reads "by an index, for a field" 24 ~indexes:by_k by_x;
  reads "for a variable" 24 ~indexes:by_k by_variable;
  reads "for a range" (34 + 28 + 22 + 16) ~indexes:by_k since;
  reads "all at once without one" 40 by_x;
  reads "for a variable, all at once" 40 by_variable;
  reads "what is the same for all" 6 ~indexes:by_k same

let%test_unit "what is another one each time" =
  with_both (fun db c ->
      let view name pipeline = Engine.create_collection db (Engine.collection db name) ~kind:(Kind.view ~on:"others" (List.map (parsed ~at:"") pipeline)) () in
      view "numbered" [ {|{"$set": {"r": {"$rand": {}}}}|} ];
      view "above" [ {|{"$unionWith": "numbered"}|} ];
      let different join =
        let docs = Engine.aggregate db c [ parsed ~at:"found" join; d [ ("$group", d [ ("_id", s "$found") ]) ] ] in
        List.length docs
      in
      let each what join = check_eq what ~show:string_of_int ~expected:(List.length mines) ~got:(different join) in
      each "of a view" {|{"$lookup": {"from": "numbered", "pipeline": [], "as": "@"}}|};
      each "of a view of another" {|{"$lookup": {"from": "above", "pipeline": [], "as": "@"}}|};
      each "of one that is looked at by a stage" {|{"$lookup": {"from": "others", "pipeline": [{"$limit": 1}, {"$unionWith": "numbered"}], "as": "@"}}|};
      each "by a field" {|{"$lookup": {"from": "numbered", "localField": "nope", "foreignField": "nope", "as": "@"}}|};
      each "of the pipeline itself" {|{"$lookup": {"from": "others", "pipeline": [{"$limit": 1}, {"$set": {"r": {"$rand": {}}}}], "as": "@"}}|};
      check "and what is not" (different {|{"$lookup": {"from": "others", "pipeline": [{"$limit": 1}], "as": "@"}}|} = 1))

(* what is read of the other collection, for each time *)
let asked pipeline =
  let times = ref [] in
  let run ~vars _ ?asked _ stages (_ : Query.Output.writing) =
    let said path = String.concat "." (List.map (fun name -> if Query.Path.kind_of "" = "." ^ name then "?" else name) (String.split_on_char '.' path)) in
    times := Option.fold ~none:"all" ~some:(fun paths -> String.concat " " (List.map said paths)) (Aggregate.paths (Aggregate.part ?asked ~vars stages)) :: !times
  in
  ignore (Aggregate.run ~host:{ Aggregate.nobody with run } (Aggregate.compile (List.map (parsed ~at:"found") pipeline)) (List.to_seq (List.filteri (fun n _ -> n < 2) mines)));
  String.concat ", " (List.rev !times)

let%test_unit "and no more than that" =
  let by_k = List.hd joins in
  let is what expected stages = check_eq what ~show:Fun.id ~expected ~got:(asked stages) in
  is "they come out" "all" [ by_k ];
  is "one field" "k v.x" [ by_k; {|{"$group": {"_id": "$@.v.x"}}|} ];
  is "one by one" "k name" [ by_k; {|{"$unwind": "$@"}|}; {|{"$project": {"@.name": 1}}|} ];
  is "what is in one of them" "k parts.? parts.a" [ by_k; {|{"$unwind": "$@"}|}; {|{"$unwind": "$@.parts"}|}; {|{"$sortByCount": "$@.parts.a"}|} ];
  is "how many there are" "k" [ by_k; {|{"$set": {"n": {"$size": "$@"}}}|}; {|{"$unset": "@"}|} ];
  is "whether there is one" "k" [ by_k; {|{"$match": {"@": {"$size": 0}}}|}; {|{"$count": "n"}|} ];
  is "all of each" "all" [ by_k; {|{"$group": {"_id": "$k", "them": {"$push": "$@"}}}|} ];
  is "one of them" "all" [ by_k; {|{"$match": {"@.0.name": "n1"}}|}; {|{"$count": "n"}|} ];
  is "without a part" "k name" [ by_k; {|{"$unset": "@.v"}|}; {|{"$group": {"_id": "$@.name"}}|} ];
  is "a pipeline that says so" "_id k name" [ {|{"$lookup": {"from": "others", "localField": "k", "foreignField": "k", "pipeline": [{"$project": {"name": 1}}], "as": "@"}}|} ];
  is "a way through them" "_id k next v.x" [ List.nth joins 7; {|{"$group": {"_id": "$@.v.x"}}|} ];
  is "a join behind a join" "k next, name v.x" [ by_k; {|{"$lookup": {"from": "others", "localField": "@.next", "foreignField": "v.x", "as": "more"}}|}; {|{"$group": {"_id": "$more.name"}}|} ]
