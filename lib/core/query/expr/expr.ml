open Refused
open Term

type nonrec vars = vars

(* ---- paths ------------------------------------------------------------------------- *)

let rec field name = function [] -> missing | (k, v) :: rest -> if Bson.same_name k name then v else field name rest

(* through arrays: what each document in them has there *)
let rec at names (v : Bson.t) =
  match names with
  | [] -> v
  | name :: rest -> (
    match v with
    | Document d -> at rest (field name d)
    | Array l -> Array (within names l)
    | _ -> missing)

and[@tail_mod_cons] within names = function
  | [] -> []
  | (Bson.Document _ as d) :: rest -> ( match at names d with v when v == missing -> within names rest | v -> v :: within names rest)
  | _ :: rest -> within names rest

let check_field name =
  let wrong code = refuse code "%S is no name for a field" name in
  if name = "" then wrong 15998;
  if name.[0] = '$' then wrong 16410;
  if String.contains name '\000' then wrong 16411

let names_of path =
  if String.ends_with ~suffix:"." path then refuse 40353 "'%s' ends with a dot" path;
  let names = String.split_on_char '.' path in
  List.iter check_field names;
  names

let along names = function
  | Constant v -> Constant (at names v)
  | Computed f -> ( match names with [] -> Computed f | _ -> Computed (fun env -> at names (f env)))

let variable scope name =
  match (List.assoc_opt name scope.locals, List.assoc_opt name scope.vars) with
  | Some t, _ ->
    scope.frame.used <- t :: scope.frame.used;
    t
  | None, Some cell -> Computed (fun _ -> !cell)
  | None, None -> (
    match name with
    | "ROOT" | "CURRENT" -> Computed (fun env -> env.root)
    | "REMOVE" -> Constant missing
    | "NOW" -> Constant (Date (!Calendar.now ()))
    | "CLUSTER_TIME" -> Constant (Timestamp { t = Int64.to_int (Int64.div (!Calendar.now ()) 1000L); i = 1 })
    | "USER_ROLES" -> Constant (Array [])
    | _ -> refuse 17276 "there is no variable '%s'" name)

let path scope s =
  if String.starts_with ~prefix:"$$" s then begin
    let dot = Option.value ~default:(String.length s) (String.index_opt s '.') in
    let name = String.sub s 2 (dot - 2) in
    check_name ~own:true name;
    along (if dot = String.length s then [] else names_of (String.sub s (dot + 1) (String.length s - dot - 1))) (variable scope name)
  end
  else if s = "$" then refuse 16872 "'$' is no path"
  else
    match (names_of (String.sub s 1 (String.length s - 1)), List.mem_assoc "CURRENT" scope.locals) with
    | [ name ], false -> Computed (fun env -> match env.root with Document d -> field name d | _ -> missing)
    | names, _ -> along names (variable scope "CURRENT")

(* ---- objects and arrays --------------------------------------------------------------- *)

let[@tail_mod_cons] rec present env = function
  | [] -> []
  | (name, t) :: rest -> ( match value env t with v when v == missing -> present env rest | v -> (name, v) :: present env rest)

let document fields =
  if List.for_all (fun (_, t) -> is_constant t) fields then Constant (Document (present nowhere fields))
  else Computed (fun env -> Document (present env fields))

let array terms =
  let values env = Bson.Array (List.map (fun t -> or_null (value env t)) terms) in
  if List.for_all is_constant terms then Constant (values nowhere) else Computed values

(* ---- operators -------------------------------------------------------------------------- *)

let operator op =
  let rec first = function [] -> None | find :: rest -> ( match find op with None -> first rest | found -> found) in
  first [ Arithmetic.find; Logic.find; Strings.find; Regexes.find; Types.find; Convert.find; Objects.find; Arrays.find; Loops.find; Sets.find; Gather.find; Dates.find; Hashes.find; Vectors.find; Fresh.find ]

let rec build scope e = match term scope e with Constant v when scope.late -> Computed (fun _ -> v) | t -> t

and term scope (e : Bson.t) =
  match e with
  | String s when Bson.is_operator_key s -> path scope s
  | Document [ (op, arg) ] when Bson.is_operator_key op -> (
    match operator op with Some f -> f { op; arg; scope } | None -> refuse 168 "there is no operator '%s'" op)
  | Document ((op, _) :: _) when Bson.is_operator_key op -> refuse 15983 "nothing can stand beside an operator: %s" (Bson.to_string e)
  | Document fields ->
    let add read (name, e) =
      check_field name;
      if String.contains name '.' then refuse 16412 "'%s' is a path, and no name for a field" name;
      if List.mem_assoc name read then refuse 16406 "there are two fields '%s'" name;
      (name, build scope e) :: read
    in
    document (List.rev (List.fold_left add [] fields))
  | Array l -> array (List.map (build scope) l)
  | v -> Constant v

type t = { term : Term.t; size : int }

let compile ?(vars = []) e =
  let frame = { size = 0; failed = None; used = [] } in
  let term = build { vars; locals = []; depth = 0; late = false; frame; build } e in
  Option.iter raise frame.failed;
  { term; size = frame.size }

let run { term; size } root = value { root; slots = (if size = 0 then [||] else Array.make size missing) } term
let missing = missing
let truthy = truthy

(* It is enough to look at the text of an expression: what is no path is a constant, or the name of something. *)
let fields e =
  let exception Whole in
  (* [$redact] descends into all of it *)
  let is_whole s = List.exists (fun variable -> String.starts_with ~prefix:variable s) [ "$$ROOT"; "$$CURRENT"; "$$DESCEND" ] in
  let add name found = let top = Path.top name in if List.mem top found then found else top :: found in
  let rec go found (e : Bson.t) =
    match e with
    | String s when is_whole s -> raise Whole
    | String s when Bson.is_operator_key s && not (String.starts_with ~prefix:"$$" s) -> add (String.sub s 1 (String.length s - 1)) found
    | Array l -> List.fold_left go found l
    | Document d ->
      List.fold_left
        (fun found (name, e) ->
          match (name, e) with
          | ("$literal" | "$const"), _ -> found
          | "$getField", _ -> raise Whole
          | "sortBy", Bson.Document order -> List.fold_left (fun found (name, _) -> add name found) found order
          | _ -> go found e)
        found d
    | _ -> found
  in
  match go [] e with found -> Some found | exception Whole -> None
