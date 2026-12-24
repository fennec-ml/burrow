open Selector

(* What this asks of the value that is there, if that can be said. Only MinKey is before one that is missing. *)
let condition collation (sign : Comparison.sign) (v : Bson.t) =
  let beyond ~below ~equal = Some (compared collation (fun bound -> Beyond { bound; below; equal }) v) in
  match (sign, v) with
  | (Equal | Different), _ when v == Fold.missing -> Some Never
  | (Less | At_most | More | At_least), _ when v == Fold.missing ->
    let below = sign = Less || sign = At_most in Some (Beyond { bound = Min_key; below; equal = below })
  | (Equal | Different), _ -> Some (compared collation equal v)
  | Less, _ -> beyond ~below:true ~equal:false
  | At_most, _ -> beyond ~below:true ~equal:true
  | More, _ -> beyond ~below:false ~equal:false
  | At_least, _ -> beyond ~below:false ~equal:true
  | Among, Array values -> Some (one_of collation values [])
  | Among, _ -> None

(* An array on the way makes one of all that is in it, which is at no place of the document: no index has that. *)
let is_known path c =
  let is_there : Bson.t -> bool = function Array _ -> not (String.contains path '.') | _ -> true in
  match fst (written c) with Eq v -> is_there v | In (values, _) -> Array.for_all is_there values | _ -> true

(* what a selector can ask at the path if it holds, for an index *)
let known path (sign : Comparison.sign) v condition =
  if v != Fold.missing then if is_known path condition then Some (Field (path, condition)) else None
  else if sign = Equal then Some (Field (path, Eq Null))
  else None

(* the test that all pass, and the one that nobody does *)
let always = All [] and never = Any []

(* One of these decides wherever it stands, so that nobody comes to what is a mistake beside it, and those that say nothing are left out. *)
let joined tests ~decides ~says_nothing make =
  if List.memq decides tests then decides else match List.filter (( != ) says_nothing) tests with [] -> says_nothing | tests -> make tests

let read vars e =
  let compares path sign v =
    let expr sign = Expr.compile ~vars (Comparison.expression path sign v) in
    match condition vars.Vars.collation sign v with
    | None -> (Asks (expr sign), None)
    | Some condition ->
      let test sign = let expr = expr sign in Value { path = Path.parse path; missing = Expr.(truthy (run expr (Document []))); expr; condition } in
      if sign = Different then (Not_all [ test Equal ], None) else (test sign, known path sign v condition)
  in
  let rec go : Bson.t Comparison.t -> _ = function
    | Other e -> (
      let e = Expr.compile ~vars e in
      match Expr.constant e with
      | None -> (Asks e, None)
      | Some v -> if Expr.truthy v then (always, Some (And [])) else (never, Some (Or [])))
    | Compares (path, sign, v) -> compares path sign v
    | All l ->
      let tests, known = List.split (List.map go l) in
      (joined tests ~decides:never ~says_nothing:always (fun l -> All l), Some (And (List.filter_map Fun.id known)))
    | Any l ->
      let tests, known = List.split (List.map go l) in
      (joined tests ~decides:always ~says_nothing:never (fun l -> Any l), if List.mem None known then None else Some (Or (List.filter_map Fun.id known)))
  in
  match go (Comparison.read (fun e -> Expr.constant (Expr.compile ~vars e)) e) with
  | All [], _ -> And []
  | Any [], _ -> Or []
  | test, known -> Doc { reads = Expr.paths e; test; known = Option.map simplify known }
