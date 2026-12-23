open Refused
open Term

let name parts which usual =
  match part which parts with
  | None -> usual
  | Some v ->
    let name = match v with Bson.String s -> s | _ -> "" in
    check_name name;
    name

(* what [$map] and [$filter] compute for each element, of which the body knows the value and the place *)
let body c parts ~same code which =
  let item = name parts "as" "this" and index = name parts "arrayIndexAs" "IDX" in
  if item = index then refuse same "%s calls two things '%s'" c.op item;
  let scope, item = bind c.scope item in
  let scope, index = bind scope index in
  let body = c.scope.build scope (need c code which parts) in
  let counted = is_used c index in
  fun env i v ->
    assign env item v;
    if counted then assign env index (int i);
    value env body

let map c =
  let parts = unread c ~not_object:16878 ~unknown:16879 [ "input"; "as"; "arrayIndexAs"; "in" ] in
  let input = build c (need c 16880 "input" parts) in
  let body = body c parts ~same:9375801 16882 "in" in
  Computed
    (fun env ->
      match value env input with
      | v when nothing v -> Null
      | v -> Array (List.mapi (fun i v -> or_null (body env i v)) (elements 16883 c.op v)))

let limit op v =
  let wrong code = needs code op "a positive limit of 32 bits" v in
  if nothing v then max_int else match Num.to_int32 v with Some n -> if n > 0 then n else wrong 327392 | None -> wrong 327391

let filter c =
  let parts = unread c ~not_object:28646 ~unknown:28647 [ "input"; "as"; "arrayIndexAs"; "cond"; "limit" ] in
  let input = build c (need c 28648 "input" parts) in
  let test = body c parts ~same:9375802 28650 "cond" in
  let most = match part "limit" parts with None -> Constant Null | Some e -> build c e in
  let[@tail_mod_cons] rec kept env i left = function
    | v :: rest when left > 0 -> if truthy (test env i v) then v :: kept env (i + 1) (left - 1) rest else kept env (i + 1) left rest
    | _ -> []
  in
  Computed
    (fun env ->
      match value env input with
      | v when nothing v -> Null
      | v -> ( match elements 28651 c.op v with [] -> v | l -> Array (kept env 0 (limit c.op (value env most)) l)))

let reduce c =
  let parts = unread c ~not_object:40075 ~unknown:40076 [ "input"; "initialValue"; "as"; "valueAs"; "arrayIndexAs"; "in" ] in
  let input = build c (need c 40077 "input" parts) in
  let first = build c (need c 40078 "initialValue" parts) in
  let given = List.filter_map (fun which -> Option.map (fun _ -> name parts which "") (part which parts)) [ "as"; "valueAs"; "arrayIndexAs" ] in
  if List.compare_lengths (List.sort_uniq String.compare given) given <> 0 then refuse 9298401 "%s calls two things the same" c.op;
  let scope, item = bind c.scope (name parts "as" "this") in
  let scope, result = bind scope (name parts "valueAs" "value") in
  let scope, index = bind scope (name parts "arrayIndexAs" "IDX") in
  let body = c.scope.build scope (need c 40079 "in" parts) in
  let counted = is_used c index in
  let step env i v =
    assign env item v;
    if counted then assign env index (int i);
    assign env result (value env body)
  in
  Computed
    (fun env ->
      match value env input with
      | v when nothing v -> Null
      | Array l ->
        assign env result (value env first);
        List.iteri (step env) l;
        env.slots.(result.slot)
      | v -> needs 40080 c.op "an array" v)

let find : string -> (call -> t) option = function "$map" -> Some map | "$filter" -> Some filter | "$reduce" -> Some reduce | _ -> None
