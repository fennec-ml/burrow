open Selector

let runs vars e = let e = Expr.compile ~vars e in fun doc -> Expr.truthy (Expr.run e doc)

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

let read vars e =
  let compares path sign v =
    let holds sign = runs vars (Comparison.expression path sign v) in
    match condition vars.Vars.collation sign v with
    | None -> (Whole (holds sign), None)
    | Some condition ->
      let test sign = let holds = holds sign in Value { path = Path.parse path; missing = holds (Document []); holds; condition } in
      if sign = Different then (Not_all [ test Equal ], None) else (test sign, known path sign v condition)
  in
  let rec go : Bson.t Comparison.t -> _ = function
    | Other e -> (Whole (runs vars e), None)
    | Compares (path, sign, v) -> compares path sign v
    | All l -> let tests, known = List.split (List.map go l) in (All tests, Some (And (List.filter_map Fun.id known)))
    | Any l -> let tests, known = List.split (List.map go l) in (Any tests, if List.mem None known then None else Some (Or (List.filter_map Fun.id known)))
  in
  let test, known = go (Comparison.read (fun e -> Expr.constant (Expr.compile ~vars e)) e) in
  (test, Option.map simplify known)
