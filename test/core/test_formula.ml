(* How expressions become formulas: what is one node, what is computed once for each document, and what nobody is asked for. What they compute is asked in
   test/raw/test_formulas.ml. *)
open Hunt_unit
open Burrow_core
open Query.Formula

let expression json = Query.Expr.compile (Option.get (Bson.get (Ejson.of_string ("{\"e\":" ^ json ^ "}")) "e"))
let path name = Query.Path.of_names (String.split_on_char '.' name)

let compiled exprs =
  let paths = Dynarray.create () in
  let field p = match List.find_index (( = ) p) (Dynarray.to_list paths) with Some n -> n | None -> Dynarray.add_last paths p; Dynarray.length paths - 1 in
  let formula = compile ~field exprs in
  (formula, List.map Query.Path.to_string (Dynarray.to_list paths))

(* the nodes that some expressions are made of, the fields that they need, and which node each expression is *)
let is exprs ~fields ?levels ~results nodes =
  let formula, paths = compiled (List.map expression exprs) in
  check_eq "fields" ~show:(String.concat " ") ~expected:fields ~got:paths;
  check "nodes" (formula.nodes = Array.of_list nodes);
  Option.iter (fun levels -> check "levels" (formula.levels = Array.of_list ({ above = -1; rows = Documents; paths = [||] } :: levels))) levels;
  check "results" (formula.results = Array.of_list results)

let int n = Constant (Printf.sprintf "\016%c\000\000\000" (Char.chr n))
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
  let unknown = {|{"$dateToString": {"date": "$d", "format": "%Y"}}|} in
  is [ unknown; {|"$a"|}; Printf.sprintf {|{"$add": ["$b", {"$size": [[%s]]}]}|} unknown ] ~fields:[ "a" ] ~results:[ -1; 0; -1 ] [ Field (0, 0) ];
  (* but where it is not always needed, only those are who need it *)
  is [ Printf.sprintf {|{"$ifNull": ["$a", %s]}|} unknown ] ~fields:[ "a" ] ~results:[ 2 ] [ Field (0, 0); Unknown; Call (First_there, [| 0; 1 |]) ];
  (* and one with neither a test that holds nor a default is an error *)
  is [ {|{"$switch": {"branches": [{"case": "$a", "then": "$b"}]}}|} ] ~fields:[ "a"; "b" ] ~results:[ 3 ]
    [ Field (0, 0); Field (0, 1); Unknown; Call (Choose, [| 0; 1; 2 |]) ]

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
  let formula, _ = compiled [ expression (twice 9) ] in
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
