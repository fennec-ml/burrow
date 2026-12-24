(* The text of an expression is enough: what is no path is a constant, or the name of something. Each part of it is told what is wanted of its value, and
   of each variable is collected what is wanted of that: paths below it, "" for all of it, and Path.kind for what it is and how many are in it. Whoever wants
   only a field does not want to know whether there is a document. *)

let all = [ "" ]
let kind = [ Path.kind ]

(* each once, and all if they are too many to go on with *)
let settled wanted = match List.sort_uniq String.compare wanted with "" :: _ -> all | l -> if List.compare_length_with l Path.few > 0 then all else l

(* What is wanted of what has to be an array if this is wanted of each element. Of one that is no document only its place is left then, so whoever looks at the
   element itself, and not at a field of it, needs all of the array. *)
let of_each wanted = let wanted = settled wanted in if List.mem "" wanted || List.mem Path.kind wanted then all else Path.kind :: wanted

(* What is wanted of each element if this is wanted of the array. *)
let in_each = List.filter (( <> ) Path.kind)

let below path wanted = if path = "" then wanted else List.map (function "" -> path | more -> path ^ "." ^ more) wanted

(* what an operator is given under this name; of several the last one counts *)
let part_of (arg : Bson.t) name = List.fold_left (fun found (own, e) -> if String.equal own name then e else found) Bson.Null (Bson.fields arg)

let paths e =
  let document = ref [] in
  let ask cell path wanted = cell := List.rev_append (below path wanted) !cell in
  let along env wanted s =
    let from i = String.sub s i (String.length s - i) in
    let start, path =
      if not (String.starts_with ~prefix:"$$" s) then ("CURRENT", from 1)
      else match String.index_opt s '.' with Some dot -> (String.sub s 2 (dot - 2), from (dot + 1)) | None -> (from 2, "")
    in
    match List.assoc_opt start env with
    | Some cell -> ask cell path wanted
    (* [$redact] goes down into all of it *)
    | None -> if start = "DESCEND" then ask document "" all
  in
  let rec go env wanted : Bson.t -> unit = function
    | String s -> if Bson.is_operator_key s then along env wanted s
    | Array l -> List.iter (go env all) l
    | Document [ (op, arg) ] when Bson.is_operator_key op -> operator env wanted op arg
    (* beside the operator of a window there is the window *)
    | Document parts -> List.iter (fun (name, e) -> if Bson.is_operator_key name then operator env all name e else go env all e) parts
    | _ -> ()
  and operator env wanted op arg =
    let list = match arg with Array l -> l | e -> [ e ] and given = part_of arg in
    let called name ~usual = match given name with String name -> name | _ -> usual in
    let input wanted = go env (of_each wanted) (given "input") in
    match (op, list) with
    | ("$literal" | "$const"), _ -> ()
    | ("$size" | "$type" | "$isArray" | "$isNumber" | "$and" | "$or" | "$not"), _ -> List.iter (go env kind) list
    | ("$eq" | "$ne" | "$gt" | "$gte" | "$lt" | "$lte" | "$cmp"), ([ e; (Null | Array []) ] | [ (Null | Array []); e ]) -> go env kind e
    (* ---- one of several ---- *)
    | "$cond", [ test; yes; no ] -> go env kind test; go env wanted yes; go env wanted no
    | "$cond", _ -> go env kind (given "if"); go env wanted (given "then"); go env wanted (given "else")
    | "$ifNull", _ -> List.iter (go env (Path.kind :: wanted)) list
    | "$switch", _ ->
      let branch b = go env kind (part_of b "case"); go env wanted (part_of b "then") in
      List.iter branch (match given "branches" with Array l -> l | _ -> []);
      go env wanted (given "default")
    (* ---- variables ---- *)
    | "$let", _ ->
      let vars = Bson.fields (given "vars") in
      let cells = List.map (fun (name, _) -> (name, ref [])) vars in
      go (cells @ env) wanted (given "in");
      List.iter (fun (name, e) -> go env (settled !(List.assoc name cells)) e) vars
    | "$map", _ ->
      let element = ref [] in
      go ((called "as" ~usual:"this", element) :: env) (in_each wanted) (given "in");
      input !element
    | "$filter", _ ->
      let element = ref (in_each wanted) in
      go ((called "as" ~usual:"this", element) :: env) kind (given "cond");
      go env all (given "limit");
      input !element
    | "$reduce", _ ->
      let element = ref [] in
      go env all (given "initialValue");
      go ((called "valueAs" ~usual:"value", ref []) :: (called "as" ~usual:"this", element) :: env) all (given "in");
      input !element
    (* ---- elements of an array ---- *)
    | ("$sortArray" | "$topN" | "$bottomN" | "$top" | "$bottom" | "$firstN" | "$lastN"), _ when given "input" <> Null ->
      let order = match given "sortBy" with Document order -> List.map fst order | Null -> [] | _ -> all in
      input (order @ match op with "$top" | "$bottom" -> wanted | _ -> in_each wanted);
      go env all (given "n")
    (* of a group, whose documents are put in an order *)
    | ("$topN" | "$bottomN" | "$top" | "$bottom"), _ ->
      List.iter (fun (path, _) -> ask document path all) (Bson.fields (given "sortBy"));
      go env all arg
    | ("$first" | "$last" | "$arrayElemAt"), array :: place -> go env (of_each wanted) array; List.iter (go env all) place
    | ("$slice" | "$reverseArray"), array :: places -> go env (of_each (in_each wanted)) array; List.iter (go env all) places
    | "$concatArrays", _ -> List.iter (go env (of_each (in_each wanted))) list
    | "$getField", _ ->
      let field, input = match given "field" with Null -> (arg, Bson.String "$$CURRENT") | field -> (field, given "input") in
      let name = match field with String s when not (Bson.is_operator_key s) -> s | Document [ (("$literal" | "$const"), String s) ] -> s | _ -> "" in
      (* a name can have dots, which no path can say *)
      if name = "" || String.contains name '.' then (go env all field; go env all input) else go env (Path.kind :: below name wanted) input
    | _ -> go env all arg
  in
  go [ ("CURRENT", document); ("ROOT", document) ] all e;
  match List.sort_uniq String.compare !document with "" :: _ -> None | paths -> Some paths
