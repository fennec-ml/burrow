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
        let of_others ask =
          let effort = Effort.make () in
          ask effort [ parsed ~at:"found" join ];
          List.fold_left (fun n (look : Effort.look) -> if look.collection = "others" then n + look.documents else n) 0 (Effort.looks effort)
        in
        check_eq what ~show:string_of_int ~expected ~got:(of_others (fun effort stages -> ignore (Engine.aggregate db ~effort c stages)));
        (* here it is once in each of five rounds, if they ask together *)
        let as_bytes = of_others (fun effort stages -> ignore (Engine.aggregate_encoded db ~effort c stages)) in
        let most = if indexes = [] then expected else 5 * expected in
        check (Printf.sprintf "%s, as bytes: %d documents read" what as_bytes) (as_bytes >= expected && as_bytes <= most))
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

let%test_unit "and what many look for is not found for each of them" =
  with_db (fun db ->
      let ours = Engine.collection db "ours" and its = Engine.collection db "its" in
      ignore (Engine.insert_many db its (List.init 200 (fun n -> d [ ("_id", i n); ("a", i (n / 20)) ])));
      ignore (Engine.insert_many db ours (List.init 1000 (fun n -> d [ ("_id", i n); ("x", i (n mod 10)); ("y", l [ i (n mod 10); i (n mod 9) ]) ])));
      index db its [ ("a", up) ];
      let looked local =
        let effort = Effort.make () in
        let join = d [ ("$lookup", d [ ("from", s "its"); ("localField", s local); ("foreignField", s "a"); ("as", s "found") ]) ] in
        let docs = List.map Codec.decode (Engine.aggregate_encoded db ~effort ours [ join ]) in
        let found doc = List.length (Option.get (Bson.get_list doc "found")) in
        let of_its (look : Effort.look) = if look.collection = "its" then look.documents else 0 in
        (List.fold_left (fun n doc -> n + found doc) 0 docs, List.fold_left (fun n look -> n + of_its look) 0 (Effort.looks effort))
      in
      let found, read = looked "x" in
      check (Printf.sprintf "%d found, %d read" found read) (found = 20_000 && read <= 1000);
      let found, read = looked "y" in
      (* for 108 of them both are the same *)
      check (Printf.sprintf "of two: %d found, %d read" found read) (found = 40_000 - (20 * 108) && read <= 1000))

(* A value that is too long for a key is looked for alone. *)
let%test_unit "nor for each of those that ask alone, as far as there is room" =
  let read bytes =
    with_db (fun db ->
        let ours = Engine.collection db "ours" and its = Engine.collection db "its" and id n = s (string_of_int n ^ String.make bytes 'x') in
        ignore (Engine.insert_many db its (List.init 60 (fun n -> d [ ("_id", id n) ])));
        ignore (Engine.insert_many db ours (List.init 180 (fun n -> d [ ("_id", i n); ("x", id (n mod 60)) ])));
        let join = d [ ("$lookup", d [ ("from", s "its"); ("localField", s "x"); ("foreignField", s "_id"); ("as", s "found") ]) ] in
        let one = d [ ("$match", d [ ("found", d [ ("$size", i 1) ]) ]) ] and effort = Effort.make () in
        let found = Engine.aggregate_encoded db ~effort ours [ join; one ] in
        check "all are found" (List.length found = 180);
        List.fold_left (fun n (look : Effort.look) -> if look.collection = "its" then n + look.documents else n) 0 (Effort.looks effort))
  in
  check_eq "each once" ~show:string_of_int ~expected:60 ~got:(read 1000);
  check_eq "each time, for they are too large to be kept" ~show:string_of_int ~expected:180 ~got:(read 100_000)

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

(* ---- many together --------------------------------------------------------------------------------------- *)

(* Those that look for a value through an index are asked together. With this stage, which changes nothing, each is asked by itself. *)
let by_itself = d [ ("$redact", s "$$KEEP") ]

(* What nobody can say from the entries once a single one of them is too long for its key, so there are such values only in some rounds; and texts that a collation
   takes for the same. *)
let documents n =
  let is_long doc = String.length (Codec.encode doc) > 1000 in
  let rec in_any_case : Bson.t -> Bson.t = function
    | String text when Random.int 3 = 0 -> String (String.uppercase_ascii text)
    | String "z" when Random.bool () -> Regex { pattern = "x"; options = "" }
    | Array l -> Array (List.map in_any_case l)
    | Document fields -> Document (List.map (fun (name, v) -> (name, if name = "_id" then v else in_any_case v)) fields)
    | v -> v
  in
  let rec document () = match in_any_case (Test_random.document ()) with doc when n mod 4 > 0 && is_long doc -> document () | doc -> doc in
  let rec value () = match in_any_case (Test_random.value ()) with v when n mod 4 > 0 && is_long (d [ ("v", v) ]) -> value () | v -> v in
  (document, value)

let ignoring_case = d [ ("locale", s "en"); ("strength", i 2) ]

(* [ours] have something at x and y by which they look for [its], through an index or without one. *)
let with_ours_and_its ?(many = 100) n f =
  let open Test_random in
  let ways = [ ("a", [ ("a", up) ]); ("a", [ ("a", down); ("b", up) ]); ("a", [ ("a", s "hashed") ]); ("a.k", [ ("a.k", up); ("c", down) ]); ("_id", [ ("b", up) ]); ("_id", []) ] in
  with_db (fun db ->
      Random.init n;
      next := 0;
      let document, value = documents n in
      let ours = Engine.collection db "ours" and its = Engine.collection db "its" in
      (match n mod 5 with
       | 1 -> Engine.create_collection db its ~kind:(Kind.capped 10_000_000) ()
       | 2 -> Engine.ensure_collation db its ignoring_case
       | 3 -> List.iter (fun c -> Engine.ensure_collation db c ignoring_case) [ ours; its ]
       | _ -> ());
      let foreign, keys = pick ways in
      if keys <> [] then index ~sparse:(n mod 7 = 3) db its keys;
      Engine.create_collection db (Engine.collection db "view") ~kind:(Kind.view ~on:"its" [ d [ ("$match", d [ ("b", d [ ("$exists", Bson.bool true) ]) ]) ] ]) ();
      for _ = 1 to many / 5 * Random.int 6 do ignore (try_ (fun () -> Engine.insert db its (document ()))) done;
      (* and whether nothing of it was refused *)
      let change db tx =
        let its = Engine.collection db "its" and there name = d [ (name, d [ ("$exists", Bson.bool (Random.bool ())) ]) ] and is_done = ref true in
        let attempt f = if Result.is_error (try_ f) then is_done := false in
        for _ = 1 to 10 do attempt (fun () -> ignore (Engine.insert db ?tx its (document ()))) done;
        let anew = d [ ("$set", d [ (pick [ "a"; "b"; "c" ], value ()) ]) ] in
        attempt (fun () -> ignore (Engine.update db ?tx its ~multi:(Random.bool ()) ~upsert:false (there "b") anew));
        if Random.int 3 > 0 then attempt (fun () -> ignore (Engine.remove db ?tx its ~multi:(Random.int 4 = 0) (there "c")));
        !is_done
      in
      let ids = Array.of_list (Bson.Null :: List.filter_map (fun doc -> Bson.get doc "_id") (Engine.find db its (d []))) in
      let one () = if Random.bool () then ids.(Random.int (Array.length ids)) else value () in
      let some name = match Random.int 6 with 0 -> [] | 1 -> [ (name, l (List.init (Random.int 4) (fun _ -> one ()))) ] | _ -> [ (name, one ()) ] in
      for n = 1 to many do ignore (Engine.insert db ours (d ((("_id", i n) :: some "x") @ some "y" @ [ ("n", i (n mod 7)) ]))) done;
      f db ~foreign ~change)

(* Each asks what has been committed, then a transaction that has changed something, and then a draft, of which there is nothing left to ask once something was
   refused in it. *)
let in_each db ~change ~asks ask =
  for _ = 1 to asks do ask db None done;
  let tx = Engine.begin_txn db in
  ignore (change db (Some tx));
  for _ = 1 to 3 do ask db (Some tx) done;
  Engine.abort_txn db tx;
  let draft = Engine.draft db in
  if change draft None then for _ = 1 to 3 do ask draft None done;
  Engine.end_draft draft

let%test_unit "what many find together is what each of them finds" =
  let open Test_random in
  let round n =
    with_ours_and_its n (fun db ~foreign ~change ->
        let ask db tx =
          let ours = Engine.collection db "ours" in
          let own = if Random.int 3 = 0 then [ (pick [ "b"; "c" ], condition ()) ] else [] in
          let show = if Random.int 3 = 0 then [ d [ ("$project", d [ (pick [ "b"; "c.k"; "a" ], i 1) ]) ] ] else [] in
          let by_field = [ ("localField", s "x"); ("foreignField", s foreign) ] in
          let compared = d [ ("$expr", d [ (pick [ "$eq"; "$eq"; "$in" ], l [ s ("$" ^ foreign); s "$$x" ]) ]) ] in
          let its_own = if own = [] then [] else [ d [ ("$match", d own) ] ] in
          let more, pipeline =
            if Random.bool () then (by_field, its_own @ show) else ([ ("let", d [ ("x", s "$x") ]) ], (d [ ("$match", compared) ] :: its_own) @ show) in
          let from = pick [ "its"; "its"; "its"; "view" ] in
          let join pipeline = d [ ("$lookup", d ([ ("from", s from); ("as", s "found") ] @ more @ [ ("pipeline", l pipeline) ])) ] in
          let behind = pick [ []; []; [ d [ ("$unwind", s "$found") ] ]; [ d [ ("$project", d [ ("found._id", i 1) ]) ] ]; [ d [ ("$limit", i (1 + Random.int 40)) ] ] ] in
          let answer pipeline = answered (fun () -> Engine.aggregate db ?tx ours (join pipeline :: behind)) in
          let expected = answer (pipeline @ [ by_itself ]) and got = answer pipeline in
          if not (is_same expected got) then
            fail (Printf.sprintf "round %d: %s\nexpected: %s\ngot:      %s" n (Bson.to_string (join pipeline)) (shown expected) (shown got))
        in
        in_each db ~change ~asks:6 ask)
  in
  for n = 1 to 70 do round n done

(* up to three of them, one behind the other, with something else before and between them *)
let some_joins ~foreign =
  let open Test_random in
  let first =
    pick
      [ []; []; [ d [ ("$sort", d [ ("n", up); ("_id", down) ]) ]; d [ ("$limit", i (1 + Random.int 30)) ] ];
        [ d [ ("$match", d [ ("n", i (Random.int 7)) ]) ] ]; [ d [ ("$group", d [ ("_id", s "$x"); ("y", d [ ("$last", s "$y") ]) ]) ] ] ]
  in
  let join () =
    let into = pick [ "found"; "x"; "y"; "other"; "other.b" ] in
    let from = pick [ "its"; "its"; "its"; "ours"; "view"; "nobody" ] and field = pick [ "_id"; foreign ] in
    let local = pick [ "x"; "y"; "_id"; "found._id"; "other.a" ] in
    let unwind more = [ d [ ("$unwind", d (("path", s ("$" ^ pick [ into; into; into; "x" ])) :: more)) ] ] in
    d [ ("$lookup", d [ ("from", s from); ("localField", s local); ("foreignField", s field); ("as", s into) ]) ]
    :: pick
         [ []; [ d [ ("$unwind", s ("$" ^ into)) ] ]; unwind [ ("preserveNullAndEmptyArrays", Bson.bool (Random.bool ())) ];
           unwind [ ("includeArrayIndex", s "at") ] ]
  in
  let show fields = [ d [ ("$project", d (List.map (fun (name, v) -> (name, i v)) fields)) ] ] in
  let also () =
    pick
      [ []; []; []; [ d [ ("$limit", i 9) ] ]; [ d [ ("$match", selector 1) ] ];
        [ d [ ("$match", d [ (pick [ "found.b"; "other.a.k"; "x" ], condition ()) ]) ] ]; show [ ("found.b", 1); ("y", 1) ];
        show [ ("x", 0); ("other.a", 0) ]; [ d [ ("$set", d [ ("z", s "$x") ]) ] ] ]
  in
  first @ List.concat (List.init (Random.int 4) (fun _ -> join () @ also ()))

(* For who only writes them the bytes of the documents are copied, and they are those of what the stages make. *)
let%test_unit "what is filled in without a look at it" =
  let open Test_random in
  let round n =
    with_ours_and_its ~many:40 n (fun db ~foreign ~change ->
        Engine.create_collection db (Engine.collection db "some") ~kind:(Kind.view ~on:"ours" [ d [ ("$match", d [ ("n", d [ ("$gt", i 2) ]) ]) ] ]) ();
        let ask db tx =
          let ours = Engine.collection db "ours" and some_of_ours = Engine.collection db "some" in
          let stages = some_joins ~foreign in
          let asked = pick [ ours; ours; ours; some_of_ours ] in
          let expected = answered (fun () -> List.map Codec.encode (Engine.aggregate db ?tx asked stages)) in
          Populate.at_once := pick [ 1; 300; 1 lsl 20 ];
          let got = answered (fun () -> Engine.aggregate_encoded db ?tx asked stages) in
          let is_same = match (expected, got) with Error _, Error _ -> true | _ -> expected = got in
          let shown answer = shown (Result.map (List.map Codec.decode) answer) and asked = String.concat ", " (List.map Bson.to_string stages) in
          if not is_same then fail (Printf.sprintf "round %d: %s\nexpected: %s\ngot:      %s" n asked (shown expected) (shown got))
        in
        in_each db ~change ~asks:12 ask)
  in
  let as_ever = !Populate.at_once in
  Fun.protect ~finally:(fun () -> Populate.at_once := as_ever) (fun () -> for n = 1 to 60 do round n done)

(* Several ask for the same at once: domains, each with a state of its own, and those who take turns in one that stays. There they also ask after one that was
   broken off in the middle, between the pages of a cursor, and from another domain. *)
let%test_unit "and it is the same for whoever asks" =
  let broken_off = ref 0 in
  let round n =
    with_ours_and_its ~many:80 n (fun db ~foreign ~change ->
        let all = List.init 10 (fun _ -> some_joins ~foreign) in
        let encoded ?pace ?tx db stages = answered (fun () -> Engine.aggregate_encoded db ?tx ?pace (Engine.collection db "ours") stages) in
        let value ?tx db stages = answered (fun () -> List.map Codec.encode (Engine.aggregate db ?tx (Engine.collection db "ours") stages)) in
        let values ?tx db = List.map (value ?tx db) all in
        let same expected got = match (expected, got) with Error _, Error _ -> true | _ -> expected = got in
        let is what expected got = check (Printf.sprintf "round %d: %s" n what) (List.for_all2 same expected got) in
        let elsewhere f = Eio_unix.run_in_systhread (fun () -> List.map Domain.join (List.init 2 (fun _ -> Domain.spawn f))) in
        let in_turns what ?tx db =
          let turn = ref 0 in
          let pace () = incr turn; if !turn land 7 = 0 then Eio.Fiber.yield () in
          is what (values ?tx db) (Eio.Fiber.List.map (encoded ~pace ?tx db) all)
        in
        let committed = values db in
        List.iter (is "in domains of their own" committed) (elsewhere (fun () -> List.map (encoded db) all));
        let tx = Engine.begin_txn ~snapshot:true db in
        ignore (change db None);
        in_turns "in a snapshot" ~tx db;
        let its = Engine.collection db "its" and left = ref 0 and read = ref [] in
        let whole = List.map Codec.encode (Engine.find db ~tx its (d [])) and pages = Engine.cursor db ~tx its (d []) in
        let pace () = decr left; if !left < 0 then (incr broken_off; raise Exit) in
        let after_others stages =
          left := Random.int 12;
          (match encoded ~pace ~tx db stages with _ -> () | exception Exit -> ());
          read := !read @ List.map Codec.encode (Engine.next ~tx pages 3);
          encoded ~tx db stages
        in
        is "where others were broken off" committed (List.map after_others all);
        check (Printf.sprintf "round %d: a page between two of them" n) (!read = List.filteri (fun k _ -> k < List.length !read) whole);
        let once_more () = Domain.join (Domain.spawn (fun () -> List.map (encoded ~tx db) all)) in
        is "from another domain" committed (Eio_unix.run_in_systhread once_more);
        Engine.abort_txn db tx;
        let tx = Engine.begin_txn db in
        ignore (change db (Some tx));
        in_turns "in a transaction" ~tx db;
        Engine.abort_txn db tx;
        let draft = Engine.draft db in
        if change draft None then in_turns "in a draft" draft;
        Engine.end_draft draft)
  in
  for n = 1 to 20 do round n done;
  check (Printf.sprintf "%d were broken off" !broken_off) (!broken_off > 50)

(* There are many that are the same as one of another type, and some that are the same as nothing else although they look like it. *)
let%test_unit "values of every type" =
  let numbers = Bson.[ Int 0; Int 1; Int64 1L; Float 0.; Float (-0.); Float 1.; Float 0.1; Float nan; Float infinity; Float neg_infinity; Float 0x1p53 ]
  and large = Bson.[ Int64 9007199254740993L; Decimal128 "9007199254740993"; Decimal128 "9007199254740992" ]
  and decimals = List.map (fun s -> Bson.Decimal128 s) [ "1"; "1.0"; "0"; "-0"; "0E+3"; "0.1"; "NaN"; "Infinity"; "-Infinity"; "1E+400" ]
  and texts = Bson.[ String ""; String "a"; Symbol "a"; String "A"; String "a\000b" ]
  and code = Bson.[ Code "a"; Code_with_scope ("a", []); Code_with_scope ("a", [ ("b", Int 1) ]) ]
  and times = Bson.[ Date 0L; Date (-1L); Timestamp { t = 0; i = 1 }; Timestamp { t = 1; i = 0 }; Object_id (String.make 24 'a') ]
  and bytes = List.map (fun (subtype, data) -> Bson.Binary { subtype; data }) [ (0, "a"); (5, "a"); (2, "a"); (0, ""); (0, "aa") ]
  and documents = List.map d [ []; [ ("a", i 1) ]; [ ("a", Float 1.) ]; [ ("a", Null) ]; [ ("b", i 1) ]; [ ("$gt", i 0) ] ]
  and with_two = List.map d [ [ ("a", i 1); ("b", i 1) ]; [ ("b", i 1); ("a", i 1) ] ]
  and lists = List.map l [ []; [ i 1 ]; [ Null ]; [ l [ i 1 ] ]; [ l [] ]; [ d [ ("a", i 1) ] ]; [ s "a"; Float 0. ] ]
  and others = Bson.[ Null; Bool true; Bool false; Min_key; Max_key; Regex { pattern = "a"; options = "" }; Regex { pattern = "a"; options = "i" } ] in
  let all = List.concat [ numbers; large; decimals; texts; code; times; bytes; documents; with_two; lists; others ] in
  let having name v = List.mapi (fun n v -> d [ ("_id", i n); (name, v) ]) v @ [ d [ ("_id", i (-1)) ] ] in
  List.iter
    (fun kind ->
      with_db (fun db ->
          let ours = Engine.collection db "ours" and its = Engine.collection db "its" and by_id = Engine.collection db "by_id" in
          ignore (Engine.insert_many db ours (having "x" all));
          (* an index of hashes takes no arrays *)
          let is_taken : Bson.t -> bool = function Array _ -> kind <> s "hashed" | _ -> true in
          ignore (Engine.insert_many db its (having "a" (List.filter is_taken all)));
          ignore (Engine.insert_many db ~ordered:false by_id (List.map (fun v -> d [ ("_id", v); ("a", v) ]) all));
          index db its [ ("a", kind) ];
          let same from foreign =
            let join behind =
              let pipeline = if behind = [] then [] else [ ("pipeline", l behind) ] in
              d [ ("$lookup", d ([ ("from", s from); ("localField", s "x"); ("foreignField", s foreign); ("as", s "found") ] @ pipeline)) ]
            in
            let sorted doc =
              let found = List.sort Bson.compare (Option.get (Bson.get_list doc "found")) in
              d [ ("_id", Option.get (Bson.get doc "_id")); ("found", l found) ]
            in
            let docs = Aggregate.among (fun name -> List.to_seq (Engine.find db (Engine.collection db name) (d []))) in
            let in_memory = Aggregate.run ~host:docs (Aggregate.compile [ join [] ]) (List.to_seq (Engine.find db ours (d []))) in
            let got = Engine.aggregate db ours [ join [] ] and what = Printf.sprintf "%s of %s, by %s" foreign from (Bson.to_string kind) in
            check_docs what (List.map sorted in_memory) (List.map sorted got);
            check_docs (what ^ ", each by itself") (Engine.aggregate db ours [ join [ by_itself ] ]) got;
            check (what ^ ", as bytes") (List.map Codec.encode got = Engine.aggregate_encoded db ours [ join [] ])
          in
          same "its" "a";
          same "its" "_id";
          same "by_id" "_id";
          same "by_id" "a"))
    [ up; down; s "hashed" ]

(* The key of a longer value has only its beginning, and what a collation takes for the same has other keys where there is none. *)
let%test_unit "whose value is no key asks by itself" =
  with_db (fun db ->
      let ours = Engine.collection db "ours" and its = Engine.collection db "its" and text size last = s (String.make size 'x' ^ last) in
      let values = [ i 1; s "a"; s "A"; text 400 "a"; text 600 "a"; text 600 "b"; text 1500 "a"; text 1500 "b"; text 1500 "B" ] in
      ignore (Engine.insert_many db its (List.map (fun v -> d [ ("_id", v); ("a", v); ("b", i 1) ]) values));
      ignore (Engine.insert_many db ours (List.mapi (fun n v -> d [ ("_id", i n); ("x", v) ]) values));
      index db its [ ("a", up) ];
      let of_each ?vars foreign own =
        let join = d [ ("$lookup", d [ ("from", s "its"); ("localField", s "x"); ("foreignField", s foreign); ("pipeline", l own); ("as", s "found") ]) ] in
        List.map (fun doc -> List.length (Option.get (Bson.get_list doc "found"))) (Engine.aggregate db ?vars ours [ join ])
      in
      let has what expected got = check_eq what ~show:(fun l -> String.concat " " (List.map string_of_int l)) ~expected ~got in
      let each foreign own =
        has ("by " ^ foreign) [ 1; 1; 1; 1; 1; 1; 1; 1; 1 ] (of_each foreign own);
        has (foreign ^ ", in any case") [ 1; 2; 2; 1; 1; 1; 1; 2; 2 ] (of_each ~vars:(Query.Vars.make ~collation:ignoring_case []) foreign own)
      in
      List.iter (fun foreign -> List.iter (each foreign) [ []; [ d [ ("$match", d [ ("b", i 1) ]) ] ] ]) [ "_id"; "a" ])

(* No _id is an array or a pattern, or has a name with a dollar in it. Who looks for one finds nothing, and what is beside it in an array is found. The answers
   are those of a mongod 8.3.3. *)
let%test_unit "a value that no _id can be" =
  with_db (fun db ->
      let ours = Engine.collection db "ours" and its = Engine.collection db "its" in
      let above_2 = d [ ("$gt", i 2) ] and reference = d [ ("$ref", s "r"); ("$id", i 1) ] and pattern : Bson.t = Regex { pattern = "a"; options = "" } in
      let inserted id fields = ignore (Engine.insert db its (d (("_id", id) :: fields))) in
      List.iteri
        (fun n a -> inserted (i (n + 1)) [ ("a", a) ])
        [ i 1; above_2; pattern; l [ i 1 ]; s "a"; l [ above_2; i 5 ]; d [ ("b", above_2) ] ];
      inserted reference [ ("a", reference) ];
      let values =
        [ above_2; d [ ("b", above_2) ]; l [ i 1; above_2 ]; l [ above_2 ]; l [ above_2; d [ ("b", above_2) ]; s "a" ]; pattern; l [ i 1; pattern ];
          l [ i 1; l [ i 1 ] ]; l [ l [ i 1 ] ]; l [ reference; i 1; d [ ("$in", l [ i 1 ]) ] ] ]
      in
      ignore (Engine.insert_many db ours (List.mapi (fun n v -> d [ ("_id", i n); ("x", v) ]) values));
      index db its [ ("a", up) ];
      let is what expected more =
        let join = d [ ("$lookup", d (("from", s "its") :: ("as", s "found") :: more)) ] in
        let number it = match Bson.get it "_id" with Some (Int n) -> n | _ -> 0 in
        let of_ doc = List.sort compare (List.map number (Option.get (Bson.get_list doc "found"))) in
        let show l = String.concat " " (List.map (fun ids -> Printf.sprintf "[%s]" (String.concat " " (List.map string_of_int ids))) l) in
        check_eq what ~show ~expected ~got:(List.map of_ (Engine.aggregate db ours [ join ]));
        check_eq (what ^ ", as bytes") ~show ~expected ~got:(List.map (fun doc -> of_ (Codec.decode doc)) (Engine.aggregate_encoded db ours [ join ]))
      in
      let by_field foreign = [ ("localField", s "x"); ("foreignField", s foreign) ] in
      let by_variable foreign =
        let same = d [ ("$expr", d [ ("$eq", l [ s ("$" ^ foreign); s "$$x" ]) ]) ] in
        [ ("let", d [ ("x", s "$x") ]); ("pipeline", l [ d [ ("$match", same) ] ]) ]
      in
      is "by _id" [ []; []; [ 1 ]; []; []; []; [ 1 ]; [ 1 ]; []; [ 0; 1 ] ] (by_field "_id");
      is "by _id and a variable" [ []; []; []; []; []; []; []; []; []; [] ] (by_variable "_id");
      is "by another field" [ [ 2; 6 ]; [ 7 ]; [ 1; 2; 4; 6 ]; [ 2; 6 ]; [ 2; 5; 6; 7 ]; [ 3 ]; [ 1; 3; 4 ]; [ 1; 4 ]; [ 4 ]; [ 0; 1; 4 ] ] (by_field "a");
      is "by another field and a variable" [ [ 2 ]; [ 7 ]; []; []; []; [ 3 ]; []; []; []; [] ] (by_variable "a");
      check "and none is found by it" (Engine.get db its above_2 = None && Engine.get db its (l [ i 1 ]) = None && Engine.get db its pattern = None))

(* It can know less than all of the collection, and then what the others bring would not be all of it, either. *)
let%test_unit "an index that somebody insists on is for what the pipeline begins with" =
  with_db (fun db ->
      let c = Engine.collection db "c" in
      let docs = [ [ ("_id", 1); ("b", 1); ("x", 2) ]; [ ("_id", 2); ("k", 5) ]; [ ("_id", 3); ("b", 3); ("x", 1); ("k", 5) ] ] in
      ignore (Engine.insert_many db c (List.map (fun doc -> d (List.map (fun (name, n) -> (name, i n)) doc)) docs));
      index ~sparse:true db c [ ("b", up) ];
      index db c [ ("k", up) ];
      let by name fields = [ d [ (name, d (("from", s "c") :: ("as", s "found") :: fields)) ] ] in
      let number doc = match Bson.get doc "_id" with Some (Int n) -> n | _ -> 0 in
      let is what expected stages =
        let of_ doc = (number doc, List.sort compare (List.map number (Option.value ~default:[] (Bson.get_list doc "found")))) in
        let show l = String.concat ", " (List.map (fun (id, found) -> String.concat " " (Printf.sprintf "%d:" id :: List.map string_of_int found)) l) in
        check_eq what ~show ~expected ~got:(List.map of_ (Engine.aggregate db ~hint:"b_1" c stages));
        check_eq (what ^ ", as bytes") ~show ~expected ~got:(List.map (fun doc -> of_ (Codec.decode doc)) (Engine.aggregate_encoded db ~hint:"b_1" c stages))
      in
      is "by _id" [ (1, [ 2 ]); (3, [ 1 ]) ] (by "$lookup" [ ("localField", s "x"); ("foreignField", s "_id") ]);
      is "by an index" [ (1, [ 1 ]); (3, [ 2; 3 ]) ] (by "$lookup" [ ("localField", s "k"); ("foreignField", s "k") ]);
      is "by a pipeline" [ (1, [ 2; 3 ]); (3, [ 2; 3 ]) ] (by "$lookup" [ ("pipeline", l [ d [ ("$match", d [ ("k", i 5) ]) ] ]) ]);
      is "from one to the next" [ (1, [ 2 ]); (3, [ 1; 2 ]) ]
        (by "$graphLookup" [ ("startWith", s "$x"); ("connectFromField", s "x"); ("connectToField", s "_id") ]);
      is "all of them once more" [ (1, []); (1, []); (2, []); (3, []); (3, []) ] [ d [ ("$unionWith", s "c") ]; d [ ("$sort", d [ ("_id", up) ]) ] ])

(* What many ask together costs no more than what each asks alone would, also where there is much for some of them or another index is better. *)
let%test_unit "who asks together, and who alone" =
  let look ~often ~name =
    with_db (fun db ->
        let ours = Engine.collection db "ours" and its = Engine.collection db "its" in
        let kind n = if n < often then name else if n < often + 3 then "rare" else string_of_int (n mod 100) in
        ignore (Engine.insert_many db its (List.init 4000 (fun n -> d [ ("_id", i n); ("kind", s (kind n)); ("state", i (n mod 500)); ("text", s (String.make 200 'x')) ])));
        ignore (Engine.insert_many db ours (List.mapi (fun n kind -> d [ ("_id", i n); ("kind", s kind) ]) ("rare" :: name :: List.init 50 string_of_int @ [ name; "rare" ])));
        index db its [ ("kind", up) ];
        let looked pipeline =
          let join = d [ ("$lookup", d [ ("from", s "its"); ("localField", s "kind"); ("foreignField", s "kind"); ("as", s "found"); ("pipeline", l pipeline) ]) ] in
          let effort = Effort.make () in
          let docs = Engine.aggregate db ~effort ours [ join; d [ ("$project", d [ ("n", d [ ("$size", s "$found") ]) ]) ] ] in
          let looks = List.filter (fun (look : Effort.look) -> look.collection = "its") (Effort.looks effort) in
          let way (look : Effort.look) = match look.plan.scans with [ { source = Entries about; _ } ] -> about.spec.name | _ -> "all of them" in
          (docs, List.fold_left (fun n (look : Effort.look) -> n + look.documents + Effort.keys_of look) 0 looks, List.sort_uniq compare (List.map way looks))
        in
        let check_looked what pipeline =
          let docs, read, ways = looked pipeline and expected, alone, their_ways = looked (pipeline @ [ by_itself ]) in
          let show ways = String.concat " and " ways in
          check_docs what expected docs;
          (* no more than a hundred kilobytes were found in vain *)
          check (Printf.sprintf "%d of %s, %s: %d read by %s and not %d by %s" often name what read (show ways) alone (show their_ways)) (ways = their_ways && read <= alone + 1000)
        in
        let of_state = [ d [ ("$match", d [ ("state", i 7) ]) ] ] in
        check_looked "all of its kind" [];
        check_looked "those of a state" of_state;
        index db its [ ("state", up) ];
        check_looked "those of a state, by that" of_state)
  in
  List.iter (fun often -> List.iter (fun name -> look ~often ~name) [ "often"; "#" ]) [ 100; 1000; 3000 ]

let%test_unit "where an index can do more for one" =
  with_db (fun db ->
      let ours = Engine.collection db "ours" and its = Engine.collection db "its" in
      ignore (Engine.insert_many db its (List.init 5000 (fun n -> d [ ("_id", i n); ("kind", i (n mod 10)); ("state", i (n mod 500)) ])));
      ignore (Engine.insert_many db ours (List.init 50 (fun n -> d [ ("_id", i n); ("kind", i (n mod 10)); ("state", i n) ])));
      index db its [ ("kind", up); ("state", up) ];
      let looked what ~read:most ~found:expected more =
        let effort = Effort.make () in
        let docs = Engine.aggregate db ~effort ours [ d [ ("$lookup", d (("from", s "its") :: ("as", s "found") :: more)) ] ] in
        let found = List.fold_left (fun n doc -> n + List.length (Option.get (Bson.get_list doc "found"))) 0 docs in
        let read = List.fold_left (fun n (look : Effort.look) -> if look.collection = "its" then n + look.documents else n) 0 (Effort.looks effort) in
        check (Printf.sprintf "%s: %d found, %d read" what found read) (found = expected && read <= most)
      in
      let by_kind = [ ("localField", s "kind"); ("foreignField", s "kind") ] and is name = d [ ("$eq", l [ s ("$" ^ name); s ("$$" ^ name) ]) ] in
      looked "the first of them" ~read:50 ~found:50 (("pipeline", l [ d [ ("$limit", i 1) ] ]) :: by_kind);
      looked "by both" ~read:500 ~found:500
        [ ("let", d [ ("kind", s "$kind"); ("state", s "$state") ]); ("pipeline", l [ d [ ("$match", d [ ("$expr", d [ ("$and", l [ is "kind"; is "state" ]) ]) ]) ] ]) ])

let%test_unit "what lies behind an index of a time series is no document" =
  with_db (fun db ->
      let ours = Engine.collection db "ours" and its = Engine.collection db "its" in
      Engine.create_collection db its ~kind:(Kind.series ~meta:"m" "t") ();
      ignore (Engine.insert_many db its (List.init 300 (fun n -> d [ ("t", Bson.Date (Int64.of_int (n * 60_000))); ("m", i (n mod 3)); ("a", i (n mod 10)) ])));
      ignore (Engine.insert_many db ours (List.init 20 (fun n -> d [ ("_id", i n); ("x", i (n mod 4)) ])));
      List.iter (index db its) [ [ ("m", up) ]; [ ("a", up) ] ];
      let found foreign pipeline =
        let join = d [ ("$lookup", d [ ("from", s "its"); ("localField", s "x"); ("foreignField", s foreign); ("pipeline", l pipeline); ("as", s "found") ]) ] in
        Engine.aggregate db ours [ join ]
      in
      let same foreign = check_eq ("by " ^ foreign) ~show:show_docs ~expected:(found foreign [ by_itself ]) ~got:(found foreign []) in
      List.iter same [ "m"; "a" ];
      let join from foreign = d [ ("$lookup", d [ ("from", s from); ("localField", s "a"); ("foreignField", s foreign); ("as", s "found") ]) ] in
      let same_bytes c stages = check "and as bytes" (List.map Codec.encode (Engine.aggregate db c stages) = Engine.aggregate_encoded db c stages) in
      let matching name v = d [ ("$match", d [ (name, i v) ]) ] in
      List.iter (same_bytes its) [ []; [ matching "a" 3 ]; [ join "ours" "_id" ]; [ matching "m" 1; join "ours" "_id" ] ];
      List.iter (same_bytes ours) [ [ join "its" "m" ]; [ join "its" "a" ] ])

let%test_unit "no more come out than one query may have" =
  with_db ~query_limit:50 (fun db ->
      let c = Engine.collection db "t" in
      ignore (Engine.insert_many db c (List.init 100 (fun n -> d [ ("_id", i n); ("a", i (n / 10)) ])));
      index db c [ ("a", up) ];
      let of_the first behind =
        let join = d [ ("$lookup", d [ ("from", s "t"); ("localField", s "a"); ("foreignField", s "a"); ("as", s "its") ]) ] in
        List.length (Engine.aggregate_encoded db c (d [ ("$match", d [ ("_id", d [ ("$lt", i first) ]) ]) ] :: join :: behind))
      in
      let unwind = d [ ("$unwind", s "$its") ] in
      check "as many as it may" (of_the 50 [] = 50 && of_the 5 [ unwind ] = 50);
      let is_too_many = function Refused.Refused (292, _) -> true | _ -> false in
      List.iter (fun (first, behind) -> check_raises "too many" is_too_many (fun () -> ignore (of_the first behind))) [ (51, []); (6, [ unwind ]) ])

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
