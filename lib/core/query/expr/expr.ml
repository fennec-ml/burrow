open Refused
open Term

(* ---- paths ------------------------------------------------------------------------- *)

let rec field name = function [] -> missing | (k, v) :: rest -> if Bson.same_name k name then v else field name rest

(* through arrays: what each document in them has there *)
let rec at env names (v : Bson.t) =
  match names with
  | [] -> v
  | name :: rest -> (
    match v with
    | Document d -> at env rest (field name d)
    | Array l -> Array (within env names l)
    | _ -> missing)

and[@tail_mod_cons] within env names = function
  | [] -> []
  | (Bson.Document _ as d) :: rest -> (
    turn env;
    match at env names d with v when v == missing -> within env names rest | v -> v :: within env names rest)
  | _ :: rest -> within env names rest

let along names = function
  | Constant v -> Constant (at nowhere names v)
  | Computed f -> (
    match names with
    | [] -> Computed f
    | [ name ] -> Computed (fun env -> match f env with Document d -> field name d | v -> at env names v)
    | _ -> Computed (fun env -> at env names (f env)))

(* The clock is asked once, when the time is first wanted. *)
let at_one_time (vars : Vars.t) = if List.mem_assoc "NOW" vars.named then vars else Vars.and_ [ ("NOW", ref missing) ] vars

let now scope =
  let time = List.assoc "NOW" scope.vars.named in
  match !time with
  | Date ms -> ms
  | _ -> let ms = !Calendar.now () in time := Date ms; ms

let variable scope name =
  match List.assoc_opt name scope.locals with
  | Some t ->
    scope.frame.used <- t :: scope.frame.used;
    t
  | None -> (
    match (name, List.assoc_opt name scope.vars.named) with
    | "NOW", _ -> Constant (Date (now scope))
    | _, Some cell -> Computed (fun _ -> !cell)
    | _ when List.mem_assoc name scope.vars.fixed -> Constant (List.assoc name scope.vars.fixed)
    | ("ROOT" | "CURRENT"), None -> if scope.vars.scored then Computed (fun env -> Scored.bare env.root) else Computed (fun env -> env.root)
    | "REMOVE", None -> Constant missing
    | "CLUSTER_TIME", None -> Constant (Timestamp { t = Int64.to_int (Int64.div (now scope) 1000L); i = 1 })
    | "USER_ROLES", None -> Constant (Array [])
    | _ -> refuse 17276 "there is no variable '%s'" name)

let is_given name { locals; vars; _ } = List.mem_assoc name locals || List.mem_assoc name vars.named || List.mem_assoc name vars.fixed

let path scope s =
  if String.starts_with ~prefix:"$$" s then begin
    let path = String.sub s 2 (String.length s - 2) in
    let name = Path.top path in
    check_name ~own:true name;
    let start = variable scope name in
    along (List.tl (Path.names path)) start
  end
  else if s = "$" then refuse 16872 "'$' is no path"
  else
    (* CURRENT is one of its names *)
    match (Path.names ~most:(Path.most - 1) (String.sub s 1 (String.length s - 1)), is_given "CURRENT" scope) with
    | [ name ], false -> Computed (fun env -> match env.root with Document d -> field name d | _ -> missing)
    | names, _ -> along names (variable scope "CURRENT")

(* ---- objects and arrays --------------------------------------------------------------- *)

let[@tail_mod_cons] rec present env = function
  | [] -> []
  | (name, t) :: rest -> (
    turn env;
    match value env t with v when v == missing -> present env rest | v -> (name, v) :: present env rest)

let document fields =
  if List.for_all (fun (_, t) -> is_constant t) fields then Constant (Document (present nowhere fields))
  else Computed (fun env -> Document (present env fields))

let array terms =
  let values env = Bson.Array (List.map (fun t -> or_null (value env t)) terms) in
  if List.for_all is_constant terms then Constant (values nowhere) else Computed values

(* ---- operators -------------------------------------------------------------------------- *)

let operator op =
  let rec first = function [] -> None | find :: rest -> ( match find op with None -> first rest | found -> found) in
  first
    [ Arithmetic.find; Logic.find; Strings.find; Regexes.find; Types.find; Convert.find; Extended.find; Objects.find; Arrays.find; Loops.find;
      Sets.find; Gather.find; Dates.find; Hashes.find; Vectors.find; Fresh.find ]

let rec build scope e = match term scope e with Constant v when scope.late -> Computed (fun _ -> v) | t -> t

and term scope (e : Bson.t) =
  match e with
  | String s when Bson.is_operator_key s -> path scope s
  | Document [ (op, arg) ] when Bson.is_operator_key op -> (
    match operator op with Some f -> f { op; arg; scope } | None -> refuse 168 "there is no operator '%s'" op)
  | Document ((op, _) :: _) when Bson.is_operator_key op -> refuse 15983 "nothing can stand beside an operator: %s" (Bson.to_string e)
  | Document fields ->
    let seen = Hashtbl.create 8 in
    let add read (name, e) =
      Pace.step ();
      Path.check_name name;
      if String.contains name '.' then refuse 16412 "'%s' is a path, and no name for a field" name;
      if Hashtbl.mem seen name then refuse 16406 "there are two fields '%s'" name;
      Hashtbl.add seen name ();
      (name, build scope e) :: read
    in
    document (List.rev (List.fold_left add [] fields))
  | Array l -> array (List.map (build scope) l)
  | v -> Constant v

type t = { term : Term.t; size : int }

let compile ?(vars = Vars.none) ?(late = false) e =
  let frame = { size = 0; failed = None; used = [] } in
  let term = build { vars = at_one_time vars; locals = []; depth = 0; late; frame; build } e in
  Option.iter raise frame.failed;
  { term; size = frame.size }

(* a few without a call of C *)
let slots = function 0 -> [||] | 1 -> [| missing |] | 2 -> [| missing; missing |] | 3 -> [| missing; missing; missing |] | n -> Array.make n missing
let run { term; size } root = value { root; slots = slots size; turns = 0 } term
let constant { term; _ } = match term with Constant v when v != missing -> Some v | _ -> None
let missing = missing
let truthy = truthy

(* It is enough to look at the text of an expression: what is no path is a constant, or the name of something. *)
let paths e =
  let exception Whole in
  (* [$redact] descends into all of it *)
  let is_whole s = List.exists (fun variable -> String.starts_with ~prefix:variable s) [ "$$ROOT"; "$$CURRENT"; "$$DESCEND" ] in
  let path s =
    if is_whole s then raise Whole;
    if Bson.is_operator_key s && not (String.starts_with ~prefix:"$$" s) then [ String.sub s 1 (String.length s - 1) ] else []
  in
  let rec go found (e : Bson.t) =
    match e with
    | String s -> path s @ found
    | Array l -> List.fold_left go found l
    | Document d -> List.fold_left part found d
    | _ -> found
  and part found : string * Bson.t -> _ = function
    | ("$literal" | "$const"), _ -> found
    | "$getField", _ -> raise Whole
    | "$size", (String s | Array [ String s ]) -> List.map Path.length_of (path s) @ found
    | "sortBy", Document order -> List.map fst order @ found
    | _, e -> go found e
  in
  match go [] e with found -> Some (List.sort_uniq String.compare found) | exception Whole -> None

let fields e = Option.map Path.tops (paths e)
