(* How well a document answers goes with it through a pipeline, to whoever asks for it, and nobody else sees it. *)
open Burrow_core
open Hunt_unit
open Query

let of_json text = Ejson.of_string text
let score = {|{"$meta": "textScore"}|}

(* what [$text] has found: a document with an [_id] of 1 has a score of 1.5, and so on *)
let found = List.map (fun n -> Scored.put (Some (float_of_int n +. 0.5)) (of_json (Printf.sprintf {|{"_id": %d, "x": %d}|} n (n mod 2)))) [ 1; 2; 3 ]

let gives what stages expected =
  let find, rest = Aggregate.split (Aggregate.compile (List.map of_json ({|{"$match": {"$text": {"$search": "tea"}}}|} :: stages))) in
  let found = if Aggregate.scored rest then found else List.map Scored.bare found in
  let sorted = Sorter.sort (Sorter.compile ~vars:{ Vars.none with meta = Scored.text } find.sort) found in
  let got = Bson.Array (Aggregate.run rest (Seq.take (Option.value ~default:max_int find.limit) (List.to_seq sorted))) in
  check_eq ~show:Bson.to_string ~equal:Bson.equal what ~expected:(Bson.get (of_json (Printf.sprintf {|{"l": %s}|} expected)) "l" |> Option.get) ~got

let refused code stages =
  check_raises (string_of_int code) (function Refused.Refused (n, _) -> n = code | _ -> false) (fun () -> Aggregate.compile (List.map of_json stages))

let%test_unit "a score goes from stage to stage" =
  let set = Printf.sprintf {|{"$set": {"s": %s}}|} score in
  gives "a field" [ set; {|{"$limit": 1}|} ] {|[{"_id": 1, "x": 1, "s": 1.5}]|};
  gives "after others" [ {|{"$project": {"x": 1, "_id": 0}}|}; {|{"$replaceWith": {"y": "$x"}}|}; {|{"$unset": "z"}|}; set; {|{"$limit": 1}|} ] {|[{"y": 1, "s": 1.5}]|};
  gives "the best first" [ Printf.sprintf {|{"$sort": {"any": %s}}|} score; {|{"$project": {"x": 1}}|}; {|{"$limit": 1}|} ] {|[{"_id": 3, "x": 1}]|};
  gives "in a group" [ Printf.sprintf {|{"$group": {"_id": "$x", "s": {"$sum": %s}}}|} score; {|{"$sort": {"_id": 1}}|} ] {|[{"_id": 0, "s": 2.5}, {"_id": 1, "s": 5.0}]|};
  gives "in parts" [ Printf.sprintf {|{"$facet": {"a": [%s, {"$skip": 2}]}}|} set ] {|[{"a": [{"_id": 3, "x": 1, "s": 3.5}]}]|}

let%test_unit "nobody sees it who does not ask" =
  let set = Printf.sprintf {|{"$set": {"s": %s}}|} score in
  gives "the root" [ {|{"$replaceWith": {"d": "$$ROOT"}}|}; {|{"$limit": 1}|}; set ] {|[{"d": {"_id": 1, "x": 1}, "s": 1.5}]|};
  gives "a list of them" [ set; {|{"$limit": 1}|}; {|{"$group": {"_id": null, "d": {"$push": "$$ROOT"}}}|} ] {|[{"_id": null, "d": [{"_id": 1, "x": 1, "s": 1.5}]}]|};
  gives "the fields" [ set; {|{"$limit": 1}|}; {|{"$project": {"f": {"$objectToArray": "$$CURRENT"}}}|}; {|{"$project": {"n": {"$size": "$f"}}}|} ] {|[{"_id": 1, "n": 3}]|};
  gives "what is grouped has none" [ {|{"$group": {"_id": null}}|}; set ] {|[{"_id": null}]|};
  gives "nor what $redact lets through" [ {|{"$redact": "$$KEEP"}|}; {|{"$limit": 1}|}; set ] {|[{"_id": 1, "x": 1}]|}

let%test_unit "where there is no score" =
  let sort = Printf.sprintf {|{"$sort": {"s": %s}}|} score and text = {|{"$match": {"$text": {"$search": "tea"}}}|} in
  refused 40218 [ sort ];
  refused 40218 [ Printf.sprintf {|{"$project": {"s": %s}}|} score ];
  refused 40218 [ text; Printf.sprintf {|{"$match": {"$expr": {"$gt": [%s, 1]}}}|} score ];
  refused 40218 [ text; Printf.sprintf {|{"$lookup": {"from": "b", "as": "l", "pipeline": [%s]}}|} sort ];
  refused 40218 [ Printf.sprintf {|{"$facet": {"a": [%s]}}|} text ];
  refused 17313 [ {|{"$limit": 1}|}; text ];
  refused 17313 [ {|{"$match": {"x": 1}}|}; text ]
