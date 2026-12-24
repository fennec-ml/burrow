open Refused
open Term

let name parts which usual =
  match part which parts with
  | None -> usual
  | Some v ->
    let name = match v with Bson.String s -> s | _ -> "" in
    check_name name;
    name

(* what [$map] and [$filter] call an element and its place *)
let element_and_place c parts ~same =
  let item = name parts "as" "this" and index = name parts "arrayIndexAs" "IDX" in
  if item = index then refuse same "%s calls two things '%s'" c.op item;
  (item, index)

(* what they are made of, where they go through it, and what they compute for each element *)
let input_and body ?(others = []) c parts (item, index) =
  let input = build c (get "input" parts) in
  let scope, item = bind c.scope item in
  let scope, index = bind scope index in
  let body = c.scope.build scope (get body parts) in
  let counted = is_used c index in
  let compute env i v =
    turn env;
    assign env item v;
    if counted then assign env index (int i);
    value env body
  in
  (Loop (c.op, slot item, input :: body :: others), input, compute)

let map c =
  let parts = unread c ~needed:[ (16880, "input"); (16882, "in") ] ~not_object:16878 ~unknown:16879 [ "input"; "as"; "arrayIndexAs"; "in" ] in
  let form, input, body = input_and "in" c parts (element_and_place c parts ~same:9375801) in
  let[@tail_mod_cons] rec go env i left = function
    | [] -> []
    | v :: rest -> let v = or_null (body env i v) in let left = spend c.op left v in v :: go env (i + 1) left rest
  in
  let run env = match value env input with v when nothing v -> Bson.Null | v -> Array (go env 0 room (elements 16883 c.op v)) in
  Computed { form; run }

let limit op v =
  let wrong code = needs code op "a positive limit of 32 bits" v in
  if nothing v then max_int else match Num.to_int32 v with Some n -> if n > 0 then n else wrong 327392 | None -> wrong 327391

let filter c =
  let names = [ "input"; "as"; "arrayIndexAs"; "cond"; "limit" ] in
  let parts = unread c ~needed:[ (28648, "input"); (28650, "cond") ] ~not_object:28646 ~unknown:28647 names in
  let called = element_and_place c parts ~same:9375802 in
  let most = match part "limit" parts with None -> Constant Null | Some e -> build c e in
  let form, input, test = input_and "cond" ~others:[ most ] c parts called in
  let[@tail_mod_cons] rec kept env i left = function
    | v :: rest when left > 0 -> if truthy (test env i v) then v :: kept env (i + 1) (left - 1) rest else kept env (i + 1) left rest
    | _ -> []
  in
  let run env =
    match value env input with
    | v when nothing v -> Bson.Null
    | v -> ( match elements 28651 c.op v with [] -> v | l -> Array (kept env 0 (limit c.op (value env most)) l))
  in
  Computed { form; run }

let reduce c =
  let needed = [ (40077, "input"); (40078, "initialValue"); (40079, "in") ] and variables = [ "as"; "valueAs"; "arrayIndexAs" ] in
  let parts = unread c ~needed ~not_object:40075 ~unknown:40076 (List.map snd needed @ variables) in
  let given = List.filter_map (fun which -> Option.map (fun _ -> name parts which "") (part which parts)) variables in
  if List.compare_lengths (List.sort_uniq String.compare given) given <> 0 then refuse 9298401 "%s calls two things the same" c.op;
  let input = build c (get "input" parts) in
  let first = build c (get "initialValue" parts) in
  let scope, item = bind c.scope (name parts "as" "this") in
  let scope, result = bind scope (name parts "valueAs" "value") in
  let scope, index = bind scope (name parts "arrayIndexAs" "IDX") in
  let body = c.scope.build scope (get "in" parts) in
  let counted = is_used c index in
  let step env i v =
    turn env;
    assign env item v;
    if counted then assign env index (int i);
    let v = value env body in
    ignore (spend c.op room v);
    assign env result v
  in
  let run env =
    match value env input with
    | v when nothing v -> Bson.Null
    | Array l ->
      assign env result (value env first);
      List.iteri (step env) l;
      current env result
    | v -> needs 40080 c.op "an array" v
  in
  Computed { form = Loop (c.op, slot item, [ input; body; first ]); run }

let find : string -> (call -> t) option = function "$map" -> Some map | "$filter" -> Some filter | "$reduce" -> Some reduce | _ -> None
