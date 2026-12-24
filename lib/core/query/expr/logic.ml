open Refused
open Term

let comparison test = compared (fun _ a b -> bool (test (compare a b)))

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
    | terms ->
      let all = many terms in
      Computed { form = Operator (c.op, terms); run = (fun env -> bool (List.exists (fun t -> truthy (value env t) = decides) all = decides)) }

let cond c =
  let part = apart c (build c) in
  let test, yes, no =
    match c.arg with
    | Document _ ->
      let parts = named_by (fun _ -> part) c ~not_object:16020 ~unknown:17083 [ "if"; "then"; "else" ] in
      let test = need c 17080 "if" parts in
      let yes = need c 17081 "then" parts in
      (test, yes, need c 17082 "else" parts)
    | _ -> ( match List.map part (arguments c) with [ a; b; d ] -> (a, b, d) | l -> exactly c 3 l)
  in
  match keep c test with
  | Computed { run; _ } as test ->
    let yes = keep c yes and no = keep c no in
    Computed { form = Operator (c.op, [ test; yes; no ]); run = (fun env -> value env (if truthy (run env) then yes else no)) }
  | Constant v ->
    keep_error c yes;
    keep_error c no;
    keep c (if truthy v then yes else no)

let if_null c =
  let terms = all c in
  if List.compare_length_with terms 2 < 0 then refuse 1257300 "%s needs at least two arguments, had: %d" c.op (List.length terms);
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
  match needed terms with
  | [ t ] -> t
  | terms -> let all = many terms in Computed { form = Operator (c.op, terms); run = (fun env -> first env all) }

(* A constant case decides when the expression is read whether its branch is dropped, or the ones after it. *)
let switch c =
  let part = apart c (build c) in
  let branch arg =
    let parts = named_by (fun _ -> part) { c with arg } ~not_object:40062 ~unknown:40063 [ "case"; "then" ] in
    let case = need c 40064 "case" parts in
    (case, need c 40065 "then" parts)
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
  let rec kept before = function
    | [] -> (List.rev before, default)
    | (case, result) :: rest -> (
      match keep c case with
      | Constant v when truthy v -> (List.rev before, Some (keep c result))
      | Constant _ -> kept before rest
      | case -> kept ((case, keep c result) :: before) rest)
  in
  let none code = refuse code "no branch of %s is true, and it has no default" c.op in
  match kept [] branches with
  | [], Some default -> default
  | [], None -> combine c [] (fun _ -> none 40069)
  | branches, default ->
    let form = Operator (c.op, List.concat_map (fun (case, result) -> [ case; result ]) branches @ Option.to_list default) in
    let branches = if Wide.few branches then branches else List.map (fun (case, result) -> (in_turn case, result)) branches in
    let rec choose env = function
      | (case, result) :: rest -> if truthy (value env case) then value env result else choose env rest
      | [] -> (
        match default with
        | Some e -> value env e
        | None -> none 40066)
    in
    Computed { form; run = (fun env -> choose env branches) }

(* A variable that is a constant is replaced by it, and one that nothing uses is not computed. But MongoDB leaves some expressions as they are written, and in
   those it computes all of them. *)
let let_ c =
  let parts = unread c ~needed:[ (16876, "vars"); (16877, "in") ] ~not_object:16874 ~unknown:16875 [ "vars"; "in" ] in
  let given =
    match get "vars" parts with
    | Document d -> d
    | Array l -> List.mapi (fun i e -> (string_of_int i, e)) l
    | v -> needs 10065 c.op "an object as 'vars'" v
  in
  let add (inner, vars) (name, e) =
    (* not where the variable before it is kept *)
    let part = apart c (c.scope.build { c.scope with depth = inner.depth }) e in
    match part.term with
    | Constant _ ->
      keep_error c part;
      ({ inner with locals = (name, part.term) :: inner.locals }, vars)
    | Computed { run; _ } -> let inner, variable = bind inner name in (inner, (variable, part, run) :: vars)
  in
  let inner, vars = List.fold_left add (c.scope, []) given in
  List.iter (fun (name, _) -> check_name name) given;
  let body = c.scope.build inner (get "in" parts) in
  let vars = List.filter (fun (variable, part, _) -> keep_error c part; c.scope.late || is_used c variable) (List.rev vars) in
  List.iter (fun (_, part, _) -> ignore (keep c part)) vars;
  if vars = [] then body
  else
    let run env =
      List.iter (fun (variable, _, run) -> assign env variable (run env)) vars;
      value env body
    in
    Computed { form = Let (List.map (fun (variable, part, _) -> (slot variable, part.term)) vars, body); run }

let missing_at_times = [ "searchScoreDetails"; "searchHighlights"; "searchSequenceToken"; "indexKey"; "randVal"; "timeseriesBucketMinTime"; "timeseriesBucketMaxTime" ]
let refused = [ "searchScore"; "vectorSearchScore"; "scoreDetails"; "geoNearDistance"; "geoNearPoint"; "recordId"; "sortKey" ]

(* Nothing but a score is kept beside a document. MongoDB refuses what no stage has said of it, and leaves out what is only there at times. *)
let meta c =
  match (c.arg, c.scope.vars.meta) with
  | String name, _ when List.mem name missing_at_times -> Constant missing
  | String name, Missing when Scored.is_name name || List.mem name refused -> Constant missing
  | String name, Scores when Scored.is_name name -> opaque (fun env -> Scored.find env.root)
  | String name, _ when Scored.is_name name -> Scored.refuse name
  | String "sortKey", _ -> refuse 2 "%s: there is no 'sortKey' here" c.op
  | String name, _ when List.mem name refused -> refuse 40218 "%s: there is no '%s' here" c.op name
  | String name, _ -> refuse (if name = "stream" then 9692105 else 17308) "%s knows no '%s'" c.op name
  | v, _ -> needs 17307 c.op "a name" v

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
  | "$cmp" -> Some (compared (fun _ a b -> sign (compare a b)))
  | "$and" -> Some (junction ~decides:false)
  | "$or" -> Some (junction ~decides:true)
  | "$not" -> Some (unary (fun _ v -> bool (not (truthy v))))
  | "$cond" -> Some cond
  | "$ifNull" -> Some if_null
  | "$switch" -> Some switch
  | "$let" -> Some let_
  | _ -> None
