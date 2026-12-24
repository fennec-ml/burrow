(* What an expression says it reads: whoever has the documents decodes no more than that. That it is enough is asked in test/raw/test_paths.ml. *)
open Hunt_unit
open Burrow_core
open Query

(* a path with .? behind it asks only what is there *)
let said =
  let one path = if String.ends_with ~suffix:Path.kind path then String.sub path 0 (String.length path - 1) ^ "?" else path in
  function None -> "all" | Some paths -> String.concat " " (List.map one paths)

let reads expected e = check_eq e ~show:Fun.id ~expected ~got:(said (Expr.paths (Ejson.of_string e)))

let%test_unit "paths" =
  reads "a.b" {|"$a.b"|};
  reads "a c.d" {|{"$add": ["$c.d", 1, "$a"]}|};
  reads "a.b" {|"$$ROOT.a.b"|};
  reads "a" {|"$$CURRENT.a"|};
  reads "all" {|{"$bsonSize": "$$ROOT"}|};
  reads "all" {|{"$cond": ["$a", "$$DESCEND", "$$PRUNE"]}|};
  reads "" {|["a", {"$literal": "$a"}, "$$NOW", {"$const": {"$add": ["$a"]}}]|};
  reads "a b" {|{"$dateDiff": {"startDate": "$a", "endDate": "$b", "unit": "day"}}|};
  reads "a b.c" {|{"_id": {"k": "$a"}, "n": {"$sum": "$b.c"}}|};
  reads "a b" {|{"best": {"$topN": {"n": 2, "sortBy": {"a": -1}, "output": "$b"}}}|};
  (* what it is only there: elsewhere it is a name as any other *)
  reads "a b" {|{"sortBy": {"field": "$a", "direction": "$b"}}|};
  reads "a b" {|{"_id": {"sortBy": {"k": "$a"}}, "sortBy": {"$sum": "$b"}}|};
  reads "a b" {|{"$mergeObjects": [{"sortBy": {"x": "$a"}}, {"output": {"sortBy": {"y": "$b"}}}]}|}

let%test_unit "what is there, and nothing that is in it" =
  reads "a.?" {|{"$size": "$a"}|};
  reads "a.?" {|{"$type": ["$a"]}|};
  reads "a.? b.c.?" {|{"$and": ["$a", {"$not": ["$b.c"]}]}|};
  reads "a.?" {|{"$ne": ["$a", null]}|};
  reads "a.?" {|{"$gt": [[], "$a"]}|};
  reads "a" {|{"$eq": ["$a", 5]}|};
  reads "a" {|{"$eq": ["$a", {}]}|};
  reads "?" {|{"$type": "$$ROOT"}|}

let%test_unit "one of several" =
  reads "a.? b c" {|{"$cond": ["$a", "$b", "$c"]}|};
  reads "a.? b.? c.?" {|{"$size": {"$cond": {"if": "$a", "then": "$b", "else": "$c"}}}|};
  reads "a a.? b b.?" {|{"$ifNull": ["$a", "$b"]}|};
  reads "a.? a.x b.? b.x" {|{"$let": {"vars": {"v": {"$ifNull": ["$a", "$b"]}}, "in": "$$v.x"}}|};
  reads "a.? b.? c.?" {|{"$size": {"$switch": {"branches": [{"case": "$a", "then": "$b"}], "default": "$c"}}}|}

let%test_unit "variables" =
  reads "a.x b.?" {|{"$let": {"vars": {"v": "$a", "w": "$b"}, "in": [{"$type": "$$w"}, "$$v.x"]}}|};
  reads "" {|{"$let": {"vars": {"v": "$a"}, "in": 1}}|};
  reads "a.x" {|{"$let": {"vars": {"CURRENT": "$a"}, "in": "$x"}}|};
  reads "b.x" {|{"$let": {"vars": {"v": "$a"}, "in": {"$let": {"vars": {"v": "$b"}, "in": "$$v.x"}}}}|};
  reads "a.x.y" {|{"$let": {"vars": {"v": "$a"}, "in": {"$let": {"vars": {"w": "$$v.x"}, "in": "$$w.y"}}}}|};
  (* a variable of somebody else, as those of a $lookup *)
  reads "a" {|{"$add": ["$$theirs.x", "$a"]}|}

let%test_unit "what is asked of the elements" =
  reads "b l.? l.x l.y.z" {|{"$map": {"input": "$l", "as": "e", "in": {"$add": ["$$e.x", "$$e.y.z", "$b"]}}}|};
  reads "l.?" {|{"$map": {"input": "$l", "in": 1}}|};
  reads "l" {|{"$map": {"input": "$l", "in": "$$this"}}|};
  (* one that is no document is only counted if fields are asked for, so what it is takes all *)
  reads "l" {|{"$map": {"input": "$l", "in": {"$type": "$$this"}}}|};
  reads "l" {|{"$map": {"input": "$l", "in": {"$size": "$$this"}}}|};
  reads "l.? l.x.?" {|{"$map": {"input": "$l", "in": {"$size": "$$this.x"}}}|};
  reads "l.? l.x" {|{"$map": {"input": "$l", "as": "CURRENT", "in": "$x"}}|};
  reads "o.? o.l.? o.l.price o.l.qty"
    {|{"$sum": {"$map": {"input": "$o", "as": "o", "in": {"$sum": {"$map": {"input": "$$o.l", "in": {"$multiply": ["$$this.qty", "$$this.price"]}}}}}}}|};
  reads "l.? l.x l.y" {|{"$reduce": {"input": "$l", "initialValue": {"$max": "$l.y"}, "in": {"$add": ["$$value.z", "$$this.x"]}}}|};
  reads "l.? l.x" {|{"$reduce": {"input": "$l", "as": "e", "valueAs": "this", "initialValue": 0, "in": {"$add": ["$$this", "$$e.x"]}}}|};
  reads "l.? m.? m.x" {|{"$map": {"input": "$l", "as": "value", "in": {"$reduce": {"input": "$m", "initialValue": {}, "in": {"$add": ["$$value.y", "$$this.x"]}}}}}|};
  reads "l" {|{"$filter": {"input": "$l", "cond": "$$this.x"}}|};
  reads "l.? l.x n" {|{"$size": {"$filter": {"input": "$l", "cond": {"$gt": ["$$this.x", 1]}, "limit": "$n"}}}|};
  reads "l.? l.x l.y" {|{"$map": {"input": {"$filter": {"input": "$l", "cond": {"$gt": ["$$this.x", 1]}}}, "in": "$$this.y"}}|}

let%test_unit "some of the elements" =
  let x_of e = {|{"$map": {"input": |} ^ e ^ {|, "in": "$$this.x"}}|} and one e = {|{"$let": {"vars": {"one": |} ^ e ^ {|}, "in": "$$one.x"}}|} in
  reads "l" {|{"$first": "$l"}|};
  reads "l.? l.x" (one {|{"$last": "$l"}|});
  reads "l.? l.x n" (one {|{"$arrayElemAt": ["$l", "$n"]}|});
  reads "l" {|{"$type": {"$first": "$l"}}|};
  reads "l.? l.x n" (x_of {|{"$slice": ["$l", "$n"]}|});
  reads "l.?" {|{"$size": {"$slice": ["$l", 3]}}|};
  reads "l.? l.x m.? m.x" (x_of {|{"$concatArrays": ["$l", {"$reverseArray": "$m"}]}|});
  reads "l.? l.x l.y" (x_of {|{"$sortArray": {"input": "$l", "sortBy": {"y": -1}}}|});
  reads "l" (x_of {|{"$sortArray": {"input": "$l", "sortBy": 1}}|});
  reads "l.? l.x l.y n" (x_of {|{"$topN": {"input": "$l", "sortBy": {"y": -1}, "n": "$n"}}|});
  reads "l.? l.x l.y" (one {|{"$bottom": {"input": "$l", "sortBy": {"y": -1}}}|});
  reads "l" {|{"$type": {"$top": {"input": "$l", "sortBy": {"y": -1}}}}|};
  reads "l.? l.x n" (x_of {|{"$lastN": {"input": "$l", "n": "$n"}}|})

let%test_unit "a field by its name" =
  reads "? a" {|{"$getField": "a"}|};
  reads "? $a.x" {|{"$let": {"vars": {"v": {"$getField": {"$literal": "$a"}}}, "in": "$$v.x"}}|};
  reads "b.? b.a" {|{"$getField": {"field": "a", "input": "$b"}}|};
  reads "l" {|{"$map": {"input": "$l", "in": {"$getField": {"field": "a", "input": "$$this"}}}}|};
  (* no path can say these *)
  reads "all" {|{"$getField": "a.b"}|};
  reads "b" {|{"$getField": {"field": "a.b", "input": "$b"}}|};
  reads "a b" {|{"$getField": {"field": "$a", "input": "$b"}}|}

let%test_unit "of several with one name the last one counts" =
  reads "b.?" {|{"$map": {"input": "$a", "input": "$b", "in": 1}}|};
  reads "a b" {|{"$let": {"vars": {"v": "$a", "v": "$b"}, "in": "$$v"}}|}

let%test_unit "many fields, and one in the other" =
  let fields n = String.concat ", " (List.init n (fun k -> Printf.sprintf {|"$$this.f%02d"|} k)) in
  let of_all n = Printf.sprintf {|{"$map": {"input": "$l", "in": {"$sum": [%s]}}}|} (fields n) in
  check "up to 64 each by itself" (List.length (Option.get (Expr.paths (Ejson.of_string (of_all 64)))) = 65);
  reads "l" (of_all 65);
  (* here twice as many paths are asked for on each level *)
  let rec deep n = if n = 0 then {|"$$v"|} else Printf.sprintf {|{"$let": {"vars": {"v": {"$ifNull": ["$$v.a", "$$v.b"]}}, "in": %s}}|} (deep (n - 1)) in
  reads "a" (Printf.sprintf {|{"$let": {"vars": {"v": "$a"}, "in": %s}}|} (deep 60))

let%test_unit "what several stages read" =
  let reads expected stages =
    let stages = List.map Ejson.of_string stages in
    check_eq (String.concat " " (List.map Bson.to_string stages)) ~show:Fun.id ~expected ~got:(said (Aggregate.paths (Aggregate.compile stages)))
  in
  let by = {|{"$group": {"_id": "$a", "n": {"$sum": "$c"}}}|} in
  reads "a c" [ by ];
  (* what has been made does not matter, but whether there was something in its place *)
  reads "a.? b c" [ {|{"$set": {"a": {"$abs": "$b"}}}|}; by ];
  reads "a.? c" [ {|{"$unset": "a"}|}; by ]
