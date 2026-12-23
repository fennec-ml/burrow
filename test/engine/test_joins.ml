(* A stage that brings documents of another collection asks only for the fields of theirs that the stages behind it look at. Whether
   that is so nobody can tell from what comes out: it is what memory says, which has the documents whole. *)
open Support
module Aggregate = Query.Aggregate
module Matcher = Query.Matcher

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
    {|{"$lookup": {"from": "others", "pipeline": [{"$sort": {"name": 1, "_id": 1}}, {"$limit": 3}], "as": "@"}}|};
    {|{"$graphLookup": {"from": "others", "startWith": "$k", "connectFromField": "next", "connectToField": "k", "maxDepth": 1, "depthField": "depth", "as": "@"}}|};
    {|{"$graphLookup": {"from": "others", "startWith": "$v.x", "connectFromField": "v.x", "connectToField": "next", "restrictSearchWithMatch": {"tags": "t0"}, "as": "@"}}|} ]

let parsed ~at text = Ejson.of_string (String.concat at (String.split_on_char '@' text))
let answered f = match f () with docs -> Ok docs | exception Refused.Refused (code, _) -> Error code
let shown = function Ok docs -> show_docs docs | Error code -> Printf.sprintf "refused with %d" code

let in_memory pipeline =
  let matching selector = List.to_seq (List.filter (Matcher.matches (Matcher.compile selector)) others) in
  Aggregate.run ~read:(fun ?only:_ _ selector -> matching selector) (Aggregate.compile pipeline) (List.to_seq mines)

let%test_unit "whatever is asked of them, it is there" =
  with_docs mines (fun db c ->
      List.iter (fun doc -> ignore (Engine.insert db (Engine.collection db "others") doc)) others;
      let one_of all = List.nth all (Random.int (List.length all)) in
      for _ = 1 to 4000 do
        let at = if Random.int 4 = 0 then "in.found" else "found" in
        let pipeline = List.map (parsed ~at) (one_of joins :: List.init (1 + Random.int 4) (fun _ -> one_of stages)) in
        let expected = answered (fun () -> in_memory pipeline) and got = answered (fun () -> Engine.aggregate db c pipeline) in
        if shown expected <> shown got then fail (Printf.sprintf "%s\nexpected: %s\ngot:      %s" (show_docs pipeline) (shown expected) (shown got))
      done)

(* what is read of the other collection, for each time *)
let asked pipeline =
  let times = ref [] in
  let read ?only _ _ = times := Option.fold ~none:"all" ~some:(fun names -> String.concat " " (List.sort_uniq String.compare names)) only :: !times; Seq.empty in
  ignore (Aggregate.run ~read (Aggregate.compile (List.map (parsed ~at:"found") pipeline)) (Seq.return (List.nth mines 2)));
  String.concat ", " (List.rev !times)

let%test_unit "and no more than that" =
  let by_k = List.hd joins in
  let is what expected stages = check_eq what ~show:Fun.id ~expected ~got:(asked stages) in
  is "they come out" "all" [ by_k ];
  is "one field" "k v" [ by_k; {|{"$group": {"_id": "$@.v.x"}}|} ];
  is "one by one" "k name" [ by_k; {|{"$unwind": "$@"}|}; {|{"$project": {"@.name": 1}}|} ];
  is "what is in one of them" "k parts" [ by_k; {|{"$unwind": "$@"}|}; {|{"$unwind": "$@.parts"}|}; {|{"$sortByCount": "$@.parts.a"}|} ];
  is "how many there are" "k" [ by_k; {|{"$set": {"n": {"$size": "$@"}}}|}; {|{"$unset": "@"}|} ];
  is "whether there is one" "k" [ by_k; {|{"$match": {"@": {"$size": 0}}}|}; {|{"$count": "n"}|} ];
  is "all of each" "all" [ by_k; {|{"$group": {"_id": "$k", "them": {"$push": "$@"}}}|} ];
  is "one of them" "all" [ by_k; {|{"$match": {"@.0.name": "n1"}}|}; {|{"$count": "n"}|} ];
  is "without a part" "all" [ by_k; {|{"$unset": "@.v"}|}; {|{"$group": {"_id": "$@.name"}}|} ];
  is "a pipeline that says so" "_id k name" [ {|{"$lookup": {"from": "others", "localField": "k", "foreignField": "k", "pipeline": [{"$project": {"name": 1}}], "as": "@"}}|} ];
  is "a way through them" "_id k next v" [ List.nth joins 7; {|{"$group": {"_id": "$@.v.x"}}|} ];
  is "a join behind a join" "k next, name v" [ by_k; {|{"$lookup": {"from": "others", "localField": "@.next", "foreignField": "v.x", "as": "more"}}|}; {|{"$group": {"_id": "$more.name"}}|} ]

let () = exit (run ())
