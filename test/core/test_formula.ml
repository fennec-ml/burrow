(* How expressions become formulas: what is one node, what is computed once for each document, and what nobody is asked for. What they compute is asked in
   test/raw/test_formulas.ml. *)
open Hunt_unit
open Burrow_core
open Query.Formula

let expression json = Query.Expr.compile (Option.get (Bson.get (Ejson.of_string ("{\"e\":" ^ json ^ "}")) "e"))
let path name = Query.Path.of_names (String.split_on_char '.' name)

let compiled ?front ?is_told exprs =
  let paths = Dynarray.create () in
  let field p = match List.find_index (( = ) p) (Dynarray.to_list paths) with Some n -> n | None -> Dynarray.add_last paths p; Dynarray.length paths - 1 in
  Option.map (fun formula -> (formula, List.map Query.Path.to_string (Dynarray.to_list paths))) (compile ~field ?front ?is_told exprs)

(* the nodes that some expressions are made of, the fields that they need, and which node each expression is, behind the gates *)
let is ?front ?is_told ?(gates = 0) exprs ~fields ?levels ~results nodes =
  let formula, paths = Option.get (compiled ?front ?is_told (List.map expression exprs)) in
  check_eq "gates" ~show:string_of_int ~expected:gates ~got:formula.gates;
  check_eq "fields" ~show:(String.concat " ") ~expected:fields ~got:paths;
  check "nodes" (formula.nodes = Array.of_list nodes);
  Option.iter (fun levels -> check "levels" (formula.levels = Array.of_list ({ above = -1; rows = Documents; paths = [||] } :: levels))) levels;
  check "results" (formula.results = Array.of_list results)

let int n = Constant (Codec.encode (Bson.doc [ ("", Bson.int n) ]))
let elements_of ?(loose = false) input paths = { above = 0; rows = Elements_of { input; loose }; paths = Array.of_list (List.map path paths) }

let%test_unit "what occurs twice is one node" =
  is [ {|{"$multiply": ["$price", "$count"]}|}; {|{"$multiply": [{"$multiply": ["$price", "$count"]}, "$rate"]}|}; {|"$count"|} ]
    ~fields:[ "price"; "count"; "rate" ] ~levels:[] ~results:[ 2; 4; 1 ]
    [ Field (0, 0); Field (0, 1); Call (Multiply, [| 0; 1 |]); Field (0, 2); Call (Multiply, [| 2; 3 |]) ]

let%test_unit "what is constant is computed at once" =
  is [ {|{"$add": ["$a", {"$multiply": [2, 3]}]}|} ] ~fields:[ "a" ] ~results:[ 2 ] [ Field (0, 0); int 6; Call (Add, [| 0; 1 |]) ];
  is [ {|{"$cond": [{"$gt": [2, 1]}, "$a", "$b"]}|} ] ~fields:[ "a" ] ~results:[ 0 ] [ Field (0, 0) ];
  is [ {|{"$getField": "a.b"}|}; {|"$a.b"|} ] ~fields:[ "a.b"; "a.b" ] ~results:[ 0; 1 ] [ Field (0, 0); Field (0, 1) ]

let%test_unit "one that nobody but OCaml knows harms no other" =
  let unknown = {|{"$dateToParts": {"date": "$d"}}|} in
  is [ unknown; {|"$a"|}; Printf.sprintf {|{"$add": ["$b", {"$size": [[%s]]}]}|} unknown ] ~fields:[ "a" ] ~results:[ -1; 0; -1 ] [ Field (0, 0) ];
  (* but where it is not always needed, only those are who need it *)
  is [ Printf.sprintf {|{"$ifNull": ["$a", %s]}|} unknown ] ~fields:[ "a" ] ~results:[ 2 ] [ Field (0, 0); Unknown; Call (First_there, [| 0; 1 |]) ];
  (* and one with neither a test that holds nor a default is an error *)
  is [ {|{"$switch": {"branches": [{"case": "$a", "then": "$b"}]}}|} ] ~fields:[ "a"; "b" ] ~results:[ 3 ]
    [ Field (0, 0); Field (0, 1); Seldom; Call (Choose, [| 0; 1; 2 |]) ]

let%test_unit "what is the same for all elements is computed once for each document" =
  is [ {|{"$map": {"input": "$items", "in": {"$multiply": ["$$this.p", {"$add": ["$a", "$b"]}]}}}|} ]
    ~fields:[ "items"; "a"; "b" ] ~levels:[ elements_of 0 [ "p" ] ] ~results:[ 7 ]
    [ Field (0, 0); Field (1, 0); Field (0, 1); Field (0, 2); Call (Add, [| 2; 3 |]); Outer (1, 4); Call (Multiply, [| 1; 5 |]);
      Over (Array_of, { level = 1; walk = 1; steps = [| Becomes 6 |]; value = 6 }) ]

let%test_unit "one loop goes on with what another one gives" =
  is [ {|{"$sum": {"$map": {"input": {"$filter": {"input": "$items", "cond": "$$this.x"}}, "in": "$$this.p"}}}|} ]
    ~fields:[ "items" ] ~levels:[ elements_of 0 [ "x"; "p" ] ] ~results:[ 3 ]
    [ Field (0, 0); Field (1, 0); Field (1, 1); Over (Sum, { level = 1; walk = 1; steps = [| Passes 1; Becomes 2 |]; value = 2 }) ];
  (* two sums need the same elements *)
  is [ {|{"$sum": {"$map": {"input": "$items", "in": "$$this.p"}}}|}; {|{"$max": {"$map": {"input": "$items", "in": "$$this.q"}}}|} ]
    ~fields:[ "items" ] ~levels:[ elements_of 0 [ "p"; "q" ] ] ~results:[ 2; 4 ]
    [ Field (0, 0); Field (1, 0); Over (Sum, { level = 1; walk = 1; steps = [| Becomes 1 |]; value = 1 }); Field (1, 1);
      Over (Greatest, { level = 1; walk = 1; steps = [| Becomes 3 |]; value = 3 }) ];
  (* what goes over them again and needs the first answer comes later *)
  is [ {|{"$let": {"vars": {"most": {"$max": {"$map": {"input": "$l", "in": "$$this.p"}}}},
                  "in": {"$size": {"$filter": {"input": "$l", "cond": {"$eq": ["$$this.p", "$$most"]}}}}}}|} ]
    ~fields:[ "l" ] ~levels:[ elements_of 0 [ "p" ] ] ~results:[ 7 ]
    [ Field (0, 0); Field (1, -1); Field (1, 0); Over (Greatest, { level = 1; walk = 1; steps = [| Becomes 2 |]; value = 2 }); Outer (1, 3); Call (Equal, [| 2; 4 |]);
      Over (Size, { level = 1; walk = 2; steps = [| Passes 5 |]; value = 1 }); Call (After, [| 3; 6 |]) ]

let%test_unit "elements that are not always needed are gone through for themselves" =
  is [ {|{"$cond": ["$f", {"$size": {"$filter": {"input": "$l", "cond": "$$this.a"}}}, {"$size": {"$filter": {"input": "$l", "cond": "$$this.b"}}}]}|} ]
    ~fields:[ "f"; "l" ] ~levels:[ elements_of 1 [ "a" ]; elements_of 1 [ "b" ] ] ~results:[ 8 ]
    [ Field (0, 0); Field (0, 1); Field (1, -1); Field (1, 0); Over (Size, { level = 1; walk = 1; steps = [| Passes 3 |]; value = 2 }); Field (2, -1); Field (2, 0);
      Over (Size, { level = 2; walk = 1; steps = [| Passes 6 |]; value = 5 }); Call (Choose, [| 0; 4; 7 |]) ]

let%test_unit "a path through an array of documents makes no array" =
  is [ {|{"$sum": "$items.p"}|} ] ~fields:[ "items.p"; "items" ] ~levels:[ elements_of ~loose:true 0 []; elements_of 3 [ "p" ] ] ~results:[ 7 ]
    [ Field (0, 0); Field (1, -1); Over (Sum, { level = 1; walk = 1; steps = [||]; value = 1 }); Field (0, 1); Field (2, 0);
      Over (Sum, { level = 2; walk = 1; steps = [||]; value = 4 }); Call (Is_array, [| 3 |]); Call (Choose, [| 6; 5; 2 |]) ]

let%test_unit "turns" =
  is [ {|{"$reduce": {"input": "$items", "initialValue": 0, "in": {"$add": ["$$value", {"$multiply": ["$$this.p", "$$this.q"]}]}}}|} ]
    ~fields:[ "items" ] ~levels:[ elements_of 0 [ "p"; "q" ]; { above = 0; rows = Turns_over 1; paths = [||] } ] ~results:[ 9 ]
    [ Field (0, 0); Field (1, -1); int 0; So_far 2; Field (1, 0); Field (1, 1); Call (Multiply, [| 4; 5 |]); Outer (2, 6); Call (Add, [| 3; 7 |]);
      Reduce { over = { level = 1; walk = 1; steps = [||]; value = 1 }; turns = 2; first = 2; next = 8 } ]

let%test_unit "what is too large is left to OCaml, and nothing of it stays" =
  let rec nested n = if n = 0 then {|"$a"|} else Printf.sprintf {|{"$abs": %s}|} (nested (n - 1)) in
  let all = String.concat ", " (List.init 3000 (fun n -> Printf.sprintf {|{"$multiply": ["$b", %d]}|} (n + 2))) in
  is [ nested 90 ] ~fields:[ "a" ] ~results:[ 90 ] (Field (0, 0) :: List.init 90 (fun n -> Call (Abs, [| n |])));
  is [ nested 150; {|"$c"|}; Printf.sprintf {|{"$add": [%s]}|} all; {|{"$abs": "$c"}|} ] ~fields:[ "c" ] ~levels:[] ~results:[ -1; 0; -1; 1 ] [ Field (0, 0); Call (Abs, [| 0 |]) ]

(* each of them is used twice by the next one *)
let%test_unit "what is written small and means much" =
  let rec twice n = if n = 0 then {|"$l"|} else Printf.sprintf {|{"$map": {"input": %s, "as": "v%d", "in": {"$add": ["$$v%d", {"$size": %s}]}}}|} (twice (n - 1)) n n (twice (n - 1)) in
  let formula, _ = Option.get (compiled [ expression (twice 9) ]) in
  check "few nodes, or none" (Array.length formula.nodes <= 2000)

let%test_unit "what only lies in the document is no work" =
  let is json expected =
    check_eq json ~show:(Option.fold ~none:"none" ~some:(fun names -> "$" ^ String.concat "." names)) ~expected ~got:(Query.Expr.names (expression json))
  in
  is {|"$a.b"|} (Some [ "a"; "b" ]);
  is {|"$$ROOT.a"|} (Some [ "a" ]);
  is {|"$$CURRENT.a.b"|} (Some [ "a"; "b" ]);
  is {|"$$ROOT"|} (Some []);
  is {|"a"|} None;
  is {|{"$abs": "$a"}|} None;
  is {|{"$let": {"vars": {"CURRENT": "$b"}, "in": "$a"}}|} None;
  let vars = Query.Vars.make [ ("CURRENT", ref (Bson.doc [ ("a", Int 5) ])) ] in
  check "of another document" (Query.Expr.names (Query.Expr.compile ~vars (Bson.str "$a")) = None)

(* ---- stages before it ---------------------------------------------------------------------------------------------------- *)

let front stages =
  let group = Bson.doc [ ("$group", Bson.doc [ ("_id", Bson.Null) ]) ] in
  let of_json json = Ejson.of_string json in
  let front, _, _ = Option.get (Query.Aggregate.grouping (Query.Aggregate.compile (List.map of_json stages @ [ group ]))) in
  front

let nothing = Constant ""
let yes = Constant (Codec.encode (Bson.doc [ ("", Bool true) ]))

let%test_unit "what a stage makes is computed where it is needed" =
  let front = front [ {|{"$set": {"x": {"$multiply": ["$a", "$b"]}, "y": "$c"}}|} ] in
  is ~front [ {|"$x"|}; {|{"$add": ["$x", "$y"]}|} ] ~fields:[ "a"; "b"; "c" ] ~results:[ 2; 4 ]
    [ Field (0, 0); Field (0, 1); Call (Multiply, [| 0; 1 |]); Field (0, 2); Call (Add, [| 2; 3 |]) ];
  (* it can fail, and then nobody may be left out who would not hear of it *)
  is ~front ~gates:1 [ {|"$y"|} ] ~fields:[ "a"; "b"; "c" ] ~results:[ 5; 3 ]
    [ Field (0, 0); Field (0, 1); Call (Multiply, [| 0; 1 |]); Field (0, 2); yes; Call (After, [| 2; 4 |]) ];
  is ~front ~is_told:(fun k -> k = 1) ~gates:1 [ {|"$x"|}; {|"$y"|} ] ~fields:[ "a"; "b"; "c" ] ~results:[ 5; 2; 3 ]
    [ Field (0, 0); Field (0, 1); Call (Multiply, [| 0; 1 |]); Field (0, 2); yes; Call (After, [| 2; 4 |]) ]

let%test_unit "what a stage only moves is no work" =
  is ~front:(front [ {|{"$project": {"a": 1, "o.p": 1, "x": "$b.c"}}|} ]) [ {|"$a.b"|}; {|"$x.d"|}; {|"$b"|}; {|"$_id"|} ]
    ~fields:[ "b.c"; "a.b"; "_id" ] ~results:[ 1; 2; 3; 4 ]
    [ Field (0, 0); Field (0, 1); Along (path "d", 0); nothing; Field (0, 2) ];
  is ~front:(front [ {|{"$replaceRoot": {"newRoot": {"p": "$a", "q": {"r": "$b"}}}}|} ]) [ {|"$q.r"|}; {|"$p"|}; {|"$a"|} ]
    ~fields:[ "a"; "b" ] ~results:[ 1; 0; 2 ]
    [ Field (0, 0); Field (0, 1); nothing ];
  is ~front:(front [ {|{"$unset": "a"}|} ]) [ {|"$a"|}; {|"$b"|} ] ~fields:[ "b" ] ~results:[ 0; 1 ] [ nothing; Field (0, 0) ]

let%test_unit "a condition is a gate, behind all that can fail before it" =
  let ask = {|{"$match": {"$expr": {"$gt": ["$x", "$a"]}}}|} in
  is ~front:(front [ {|{"$set": {"x": "$b"}}|}; ask ]) ~gates:1 [ {|"$c"|} ] ~fields:[ "b"; "a"; "c" ] ~results:[ 2; 3 ]
    [ Field (0, 0); Field (0, 1); Call (More, [| 0; 1 |]); Field (0, 2) ];
  is ~front:(front [ {|{"$set": {"x": "$b", "y": {"$abs": "$c"}}}|}; ask; {|{"$match": {"$expr": "$y"}}|} ])
    ~gates:1 [] ~fields:[ "b"; "c"; "a" ] ~results:[ 6 ]
    [ Field (0, 0); Field (0, 1); Call (Abs, [| 1 |]); Field (0, 2); Call (More, [| 0; 3 |]); Call (Both, [| 4; 2 |]); Call (After, [| 2; 5 |]) ]

(* Where each condition begins, at which path, and with what: a field of the documents, or something made. *)
let%test_unit "the condition of a selector goes along its own path" =
  let ask stages expected =
    let formula, paths = Option.get (compiled ~front:(front stages) []) in
    let one = function
      | Meets { test = At { path; _ }; asked; value } ->
        let begins = match asked with The_field -> "field" | The_value -> "value" | In_the_value -> "in" in
        Some (Printf.sprintf "%s %s %s" begins (Query.Path.to_string path) (match formula.nodes.(value) with Field (_, n) -> List.nth paths n | _ -> "made"))
      | _ -> None
    in
    check_eq (String.concat ", " stages) ~show:(String.concat ", ") ~expected ~got:(List.filter_map one (Array.to_list formula.nodes))
  in
  ask [ {|{"$set": {"x": {"$abs": "$a"}}}|}; {|{"$match": {"x": {"$gt": 5}}}|} ] [ "value x made" ];
  (* it is only somewhere else *)
  ask [ {|{"$set": {"x": "$a"}}|}; {|{"$match": {"x": 5}}|} ] [ "field a a" ];
  ask [ {|{"$set": {"x": "$a"}}|}; {|{"$match": {"x.0.b": 5}}|} ] [ "field a.0.b a.0.b" ];
  ask [ {|{"$replaceRoot": {"newRoot": "$a.b"}}|}; {|{"$match": {"c.0": 5}}|} ] [ "field a.b.c.0 a.b.c.0" ];
  ask [ {|{"$set": {"x": "$$ROOT"}}|}; {|{"$match": {"x.a.b": 5}}|} ] [ "field a.b a.b" ];
  (* an expression makes an array of all that is at such a path, and the condition goes on in that *)
  ask [ {|{"$set": {"x": "$a.b"}}|}; {|{"$match": {"x.c": 5}}|} ] [ "in c a.b" ];
  (* what is not there needs no condition *)
  ask [ {|{"$replaceRoot": {"newRoot": {"p": "$a", "q": {"r": {"$abs": "$b"}}}}}|}; {|{"$match": {"p.c": 5, "q.r": 6, "q.s": 7, "a": 8}}|} ]
    [ "field a.c a.c"; "value q.r made" ];
  (* beside what is made all is as it was, also in an array *)
  ask [ {|{"$set": {"o.p": {"$abs": "$a"}}}|}; {|{"$match": {"$or": [{"o.q": 5}, {"o.p": 6}, {"b": 7}]}}|} ] [ "field o.q o.q"; "value o.p made"; "field b b" ];
  ask [ {|{"$project": {"o.q": 1}}|}; {|{"$match": {"$or": [{"o.q.c": 5}, {"o.p": 6}, {"b": 7}]}}|} ] [ "field o.q.c o.q.c" ]

let%test_unit "what C does not know of a selector is not asked there" =
  let is_known ask = Option.is_some (compiled ~front:(front [ {|{"$set": {"x": {"$abs": "$a"}}}|}; ask ]) []) in
  List.iter (fun ask -> check ask (is_known ask))
    [ {|{"$match": {"x": {"$regex": "^a"}}}|}; {|{"$match": {"x": {"$in": [1, null, {"$regularExpression": {"pattern": "abc", "options": "i"}}]}}}|};
      {|{"$match": {"x": {"$elemMatch": {"a": {"$gt": 5}, "b": {"$exists": false}}}}}|}; {|{"$match": {"x": {"$not": {"$size": 3}}}}|} ];
  List.iter (fun ask -> check ask (not (is_known ask)))
    [ {|{"$match": {"x": {"$regex": "a.*b"}}}|}; {|{"$match": {"x": {"$in": [1, {"$regularExpression": {"pattern": "a|b", "options": ""}}]}}}|};
      {|{"$match": {"x": {"$mod": [2, 0]}}}|}; {|{"$match": {"$or": [{"x": 5}, {"x": {"$bitsAllSet": 3}}]}}|};
      {|{"$match": {"x": {"$elemMatch": {"a": {"$not": {"$mod": [2, 0]}}}}}}|}; {|{"$match": {"$jsonSchema": {"required": ["x"]}}}|} ]

let%test_unit "with one stage that only OCaml knows there is no formula" =
  let is_known stage = Option.is_some (compiled ~front:(front [ stage ]) [ expression {|"$x"|} ]) in
  check "this one is known" (is_known {|{"$set": {"x": {"$abs": "$a"}}}|});
  check "the parts of a date" (not (is_known {|{"$set": {"x": {"$dateToParts": {"date": "$a"}}}}|}));
  check "whoever asks for it" (not (is_known {|{"$set": {"y": {"$mergeObjects": ["$a", "$b"]}}}|}))

(* Each name that leads to others takes room for a whole batch of documents, and a question can have twenty thousand. *)
let%test_unit "with very many names in names there is no calculation" =
  let paths n = List.init n (fun k -> String.concat "." (List.init 100 (Printf.sprintf "a%d_%d" k))) in
  let is_grouped paths =
    let fold k path = (Printf.sprintf "s%d" k, Bson.doc [ ("$sum", Bson.str ("$" ^ path)) ]) in
    let stage = Bson.doc [ ("$group", Bson.doc (("_id", Bson.Null) :: List.mapi fold paths)) ] in
    let front, by, _ = Option.get (Query.Aggregate.grouping (Query.Aggregate.compile [ stage ])) in
    Option.is_some (Query.Calculation.of_grouping ~front by)
  in
  let is_tested paths =
    let selector = Bson.doc (List.map (fun path -> (path, Bson.int 1)) paths) in
    Array.length (Query.Calculation.of_test (Query.Matcher.test (Query.Matcher.compile selector))).fields > 0
  in
  check "a thousand" (is_grouped (paths 10) && is_tested (paths 10));
  check "and more" (not (is_grouped (paths 11) || is_tested (paths 11)))

let%test_unit "whether the fields are all that has to be known" =
  let of_group ?(test = "{}") stages =
    let front, by, _ = Option.get (Query.Aggregate.grouping (Query.Aggregate.compile (List.map Ejson.of_string stages))) in
    Option.get (Query.Calculation.of_grouping ~test:(Query.Matcher.test (Query.Matcher.compile (Ejson.of_string test))) ~front by)
  in
  let is expected ?test stages =
    let what = String.concat ", " (Option.to_list test @ stages) in
    check_eq what ~show:string_of_bool ~expected ~got:(Query.Calculation.reads_only_fields (of_group ?test stages))
  in
  let by_key fold = Printf.sprintf {|{"$group": {"_id": "$k", "v": %s}}|} fold in
  let unknown = {|{"$dateToParts": {"date": "$t"}}|} in
  List.iter (fun fold -> is true [ by_key fold ])
    [ {|{"$sum": 1}|}; {|{"$first": "$a"}|}; {|{"$sum": {"$multiply": ["$a", "$b"]}}|}; {|{"$max": {"$dateToString": {"date": "$t"}}}|};
      {|{"$sum": {"$switch": {"branches": [{"case": "$a", "then": 1}]}}}|} ];
  List.iter (fun fold -> is false [ by_key fold ])
    [ {|{"$first": "$$ROOT"}|}; {|{"$sum": {"$bsonSize": "$$ROOT"}}|}; {|{"$sum": {"$sum": {"$map": {"input": "$items", "in": "$$this.n"}}}}|};
      Printf.sprintf {|{"$max": %s}|} unknown; Printf.sprintf {|{"$max": {"$ifNull": ["$a", %s]}}|} unknown ];
  is false [ {|{"$group": {"_id": "$$ROOT"}}|} ];
  let count = by_key {|{"$sum": 1}|} in
  List.iter (fun test -> is true ~test [ count ])
    [ {|{"a": {"$gt": 5}, "b.c": null}|}; {|{"$expr": {"$gt": ["$a", "$b"]}}|}; {|{"$or": [{"a": 5}, {"$expr": {"$lt": [{"$add": ["$a", 1]}, "$b"]}}]}|} ];
  List.iter (fun test -> is false ~test [ count ])
    [ {|{"a": {"$mod": [5, 0]}}|}; {|{"a": 5, "b": {"$not": {"$regex": "a.*b"}}}|}; {|{"$jsonSchema": {"required": ["a"]}}|};
      Printf.sprintf {|{"$expr": {"$eq": ["$a", %s]}}|} unknown; {|{"$expr": {"$gt": [{"$bsonSize": "$$ROOT"}, 100]}}|} ];
  is true [ {|{"$set": {"o.x": {"$multiply": ["$a", 2]}}}|}; {|{"$match": {"o.x": {"$gt": 5}, "o.y": 3}}|}; count ];
  is true [ {|{"$replaceRoot": {"newRoot": "$o"}}|}; count ];
  is false [ {|{"$set": {"x": "$$ROOT"}}|}; {|{"$group": {"_id": "$x"}}|} ];
  let is what expected asked = check what (Query.Calculation.reads_only_fields asked = expected) in
  is "a distinct" true (Option.get (Query.Calculation.of_values (path "a.b")));
  let is_number json expected = is json expected (Query.Calculation.of_test (Query.Matcher.test (Query.Matcher.compile (Ejson.of_string json)))) in
  is_number {|{"a": 5}|} true;
  is_number {|{"a": {"$bitsAllSet": 5}}|} false
