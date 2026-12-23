open Refused
open Term

let comparison test = binary (fun _ a b -> bool (test (compare a b)))
let sign n = int (if n < 0 then -1 else if n > 0 then 1 else 0)

(* A constant can decide the answer when the expression is read, whatever the others are; one that does not is dropped. *)
let junction ~decides c =
  let used = c.scope.frame.used in
  let terms = all c in
  if List.exists (function Constant v -> truthy v = decides | _ -> false) terms then (
    c.scope.frame.used <- used;
    Constant (Bool decides))
  else
    match List.filter (fun t -> not (is_constant t)) terms with
    | [] -> Constant (Bool (not decides))
    | terms -> Computed (fun env -> bool (List.exists (fun t -> truthy (value env t) = decides) terms = decides))

let cond c =
  let part = apart c (build c) in
  let test, yes, no =
    match c.arg with
    | Document _ ->
      let parts = named_by (fun _ -> part) c ~not_object:16020 ~unknown:17083 [ "if"; "then"; "else" ] in
      let test = need c 17080 "if" parts in
      (test, need c 17081 "then" parts, need c 17082 "else" parts)
    | _ -> ( match List.map part (arguments c) with [ a; b; d ] -> (a, b, d) | l -> exactly c 3 l)
  in
  match keep c test with
  | Computed test ->
    let yes = keep c yes and no = keep c no in
    Computed (fun env -> value env (if truthy (test env) then yes else no))
  | Constant v ->
    keep_error c yes;
    keep_error c no;
    keep c (if truthy v then yes else no)

let if_null c =
  let terms = all c in
  if List.compare_length_with terms 2 < 0 then wrong_count 1257300 c.op "two arguments or more" terms;
  let rec needed = function
    | Constant v :: (_ :: _ as rest) when nothing v -> needed rest
    | (Constant _ as t) :: _ -> [ t ]
    | t :: rest -> t :: needed rest
    | [] -> []
  in
  let rec first env = function
    | [] -> missing
    | [ last ] -> value env last
    | t :: rest -> ( match value env t with v when nothing v -> first env rest | v -> v)
  in
  match needed terms with [ t ] -> t | terms -> Computed (fun env -> first env terms)

(* A constant case decides when the expression is read whether its branch is dropped, or the ones after it. *)
let switch c =
  let part = apart c (build c) in
  let branch (b : Bson.t) =
    match b with
    | Document d ->
      let read (k, e) = if k = "case" || k = "then" then (k, part e) else refuse 40063 "a branch of %s has no '%s'" c.op k in
      let parts = List.map read d in
      let case = need c 40064 "case" parts in
      (case, need c 40065 "then" parts)
    | b -> needs 40062 c.op "objects as branches" b
  in
  let branches, default =
    match c.arg with
    | Document d ->
      List.fold_left
        (fun (branches, default) (name, (e : Bson.t)) ->
          match (name, e) with
          | "branches", Array l -> (List.map branch l, default)
          | "branches", v -> needs 40061 c.op "an array of branches" v
          | "default", e -> (branches, Some (build c e))
          | _ -> refuse 40067 "%s has no '%s'" c.op name)
        ([], None) d
    | v -> needs 40060 c.op "an object" v
  in
  if branches = [] then refuse 40068 "%s has no branches" c.op;
  let rec kept = function
    | [] -> ([], default)
    | (case, result) :: rest -> (
      match keep c case with
      | Constant v when truthy v -> ([], Some (keep c result))
      | Constant _ -> kept rest
      | Computed case ->
        let result = keep c result in
        let rest, default = kept rest in
        ((case, result) :: rest, default))
  in
  let none code = refuse code "no branch of %s is true, and it has no default" c.op in
  match kept branches with
  | [], Some default -> default
  | [], None -> combine c [] (fun _ -> none 40069)
  | branches, default ->
    let rec choose env = function
      | (case, result) :: rest -> if truthy (case env) then value env result else choose env rest
      | [] -> (
        match default with
        | Some e -> value env e
        | None -> none 40066)
    in
    Computed (fun env -> choose env branches)

(* A variable that is a constant is replaced by it, and one that nothing uses is not computed. *)
let let_ c =
  let parts = unread c ~not_object:16874 ~unknown:16875 [ "vars"; "in" ] in
  let vars = need c 16876 "vars" parts in
  let body = need c 16877 "in" parts in
  let vars = match vars with Document d -> d | v -> needs 10065 c.op "an object as 'vars'" v in
  let add (inner, vars) (name, e) =
    if name <> "CURRENT" then check_name name;
    (* not where the variable before it is kept *)
    let part = apart c (c.scope.build { c.scope with depth = inner.depth }) e in
    match part.term with
    | Constant _ ->
      keep_error c part;
      ({ inner with locals = (name, part.term) :: inner.locals }, vars)
    | Computed f -> let inner, variable = bind inner name in (inner, (variable, part, f) :: vars)
  in
  let inner, vars = List.fold_left add (c.scope, []) vars in
  let body = c.scope.build inner body in
  let vars = List.filter (fun (variable, part, _) -> keep_error c part; is_used c variable) (List.rev vars) in
  List.iter (fun (_, part, _) -> ignore (keep c part)) vars;
  if vars = [] then body
  else
    Computed
      (fun env ->
        List.iter (fun (variable, _, f) -> assign env variable (f env)) vars;
        value env body)

(* Documents here never carry any of it, but the names are known. *)
let meta c =
  match c.arg with
  | String
      ( "textScore" | "searchScore" | "vectorSearchScore" | "score" | "scoreDetails" | "searchScoreDetails" | "searchHighlights" | "searchSequenceToken" | "indexKey"
      | "sortKey" | "recordId" | "randVal" | "geoNearDistance" | "geoNearPoint" | "timeseriesBucketMinTime" | "timeseriesBucketMaxTime" ) ->
    Constant missing
  | String s -> refuse 17308 "%s knows nothing of '%s'" c.op s
  | v -> needs 17307 c.op "a name" v

let find : string -> (call -> t) option = function
  | "$literal" | "$const" -> Some (fun c -> Constant c.arg)
  | "$meta" -> Some meta
  | "$function" -> Some (fun c -> refuse 31264 "%s runs JavaScript, which is not supported" c.op)
  | "$expr" -> Some (fun c -> build c c.arg)
  | "$eq" -> Some (comparison (fun n -> n = 0))
  | "$ne" -> Some (comparison (fun n -> n <> 0))
  | "$gt" -> Some (comparison (fun n -> n > 0))
  | "$gte" -> Some (comparison (fun n -> n >= 0))
  | "$lt" -> Some (comparison (fun n -> n < 0))
  | "$lte" -> Some (comparison (fun n -> n <= 0))
  | "$cmp" -> Some (binary (fun _ a b -> sign (compare a b)))
  | "$and" -> Some (junction ~decides:false)
  | "$or" -> Some (junction ~decides:true)
  | "$not" -> Some (unary (fun _ v -> bool (not (truthy v))))
  | "$cond" -> Some cond
  | "$ifNull" -> Some if_null
  | "$switch" -> Some switch
  | "$let" -> Some let_
  | _ -> None
