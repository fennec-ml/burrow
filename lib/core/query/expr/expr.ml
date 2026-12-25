open Refused
open Term

(* ---- variables and paths ------------------------------------------------------------ *)

let root = Computed { form = Root; run = (fun env -> env.root) }

(* The clock is asked once, when the time is first wanted. *)
let at_one_time (vars : Vars.t) = if Option.is_some (Vars.find vars "NOW") then vars else Vars.and_ ~fixed:vars.fixed [ ("NOW", ref missing) ] vars

let now scope =
  let time = Option.get (Vars.find scope.vars "NOW") in
  match !time with
  | Date ms -> ms
  | _ -> let ms = !Calendar.now () in time := Date ms; ms

let variable scope name =
  match List.assoc_opt name scope.locals with
  | Some t ->
    scope.frame.used <- t :: scope.frame.used;
    t
  | None -> (
    match (name, Vars.find scope.vars name) with
    | "NOW", _ -> Constant (Date (now scope))
    | _, Some cell -> if scope.vars.fixed then Constant !cell else Computed { form = Cell cell; run = (fun _ -> !cell) }
    | ("ROOT" | "CURRENT"), None -> if scope.vars.meta <> [] then Computed { form = Root; run = (fun env -> Scored.bare env.root) } else root
    | "REMOVE", None -> Constant missing
    | "CLUSTER_TIME", None -> Constant (Timestamp { t = Int64.to_int (Int64.div (now scope) 1000L); i = 1 })
    | "USER_ROLES", None -> Constant (Array [])
    | _ -> refuse 17276 "Use of undefined variable: %s" name)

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
    let is_another = List.mem_assoc "CURRENT" scope.locals || Option.is_some (Vars.find scope.vars "CURRENT") in
    match (Path.names ~most:(Path.most - 1) (String.sub s 1 (String.length s - 1)), is_another) with
    | [ name ], false -> Computed { form = Along ([ name ], root); run = (fun env -> match env.root with Document d -> field name d | _ -> missing) }
    | names, _ -> along names (variable scope "CURRENT")

(* ---- objects and arrays --------------------------------------------------------------- *)

let[@tail_mod_cons] rec present env = function
  | [] -> []
  | (name, t) :: rest -> (
    turn env;
    match value env t with v when v == missing -> present env rest | v -> (name, v) :: present env rest)

let document fields =
  if List.for_all (fun (_, t) -> is_constant t) fields then Constant (Document (present (nowhere ()) fields))
  else Computed { form = Object fields; run = (fun env -> Document (present env fields)) }

let array terms =
  let all = many terms in
  let values env = Bson.Array (List.map (fun t -> or_null (value env t)) all) in
  if List.for_all is_constant terms then Constant (values (nowhere ())) else Computed { form = Elements terms; run = values }

(* ---- operators -------------------------------------------------------------------------- *)

let operator op =
  let rec first = function [] -> None | find :: rest -> ( match find op with None -> first rest | found -> found) in
  first
    [ Arithmetic.find; Logic.find; Strings.find; Regexes.find; Types.find; Convert.find; Extended.find; Objects.find; Arrays.find; Loops.find;
      Sets.find; Gather.find; Dates.find; Hashes.find; Vectors.find; Fresh.find ]

let rec build scope e =
  Pace.step ();
  match term scope e with Constant v when scope.late -> Computed { form = Always v; run = (fun _ -> v) } | t -> t

and term scope (e : Bson.t) =
  match e with
  | String s when Bson.is_operator_key s -> path scope s
  | Document [ (op, arg) ] when Bson.is_operator_key op -> (
    match operator op with Some f -> f { op; arg; scope } | None -> refuse 168 "Unrecognized expression '%s'" op)
  | Document ((op, _) :: _) when Bson.is_operator_key op -> refuse 15983 "An object representing an expression must have exactly one field: %s" (Bson.to_string e)
  | Document fields ->
    let seen = Hashtbl.create 8 in
    let add read (name, e) =
      Path.check_name ~alone:true name;
      if Hashtbl.mem seen name then refuse 16406 "there are two fields '%s'" name;
      Hashtbl.add seen name ();
      (name, build scope e) :: read
    in
    document (List.rev (List.fold_left add [] fields))
  | Array l -> array (List.map (build scope) l)
  | v -> Constant v

type t = { term : Term.t; size : int; spec : Bson.t }

let compile ?(vars = Vars.none) ?(late = false) e =
  let frame = { size = 0; failed = None; used = [] } in
  let term = build { vars = at_one_time vars; locals = []; depth = 0; late; frame; build } e in
  Option.iter raise frame.failed;
  { term; size = frame.size; spec = e }

(* a few without a call of C *)
let slots = function 0 -> [||] | 1 -> [| missing |] | 2 -> [| missing; missing |] | 3 -> [| missing; missing; missing |] | n -> Array.make n missing
let run { term; size; _ } root = value { root; slots = slots size; turns = 0 } term
let term t = t.term

let map form f t =
  let of_term = function Constant v -> Constant (f v) | Computed _ as term -> Computed { form = form term; run = (fun env -> f (value env term)) } in
  { t with term = of_term t.term }

let unless_array t other =
  match t.term with
  | Constant _ -> t
  | Computed _ as term ->
    let is_array = Computed { form = Operator ("$isArray", [ term ]); run = (fun env -> Bool (match value env term with Array _ -> true | _ -> false)) } in
    let run env = match value env term with Array _ -> other env.root | v -> v in
    { t with term = Computed { form = Operator ("$cond", [ is_array; opaque (fun env -> other env.root); term ]); run } }

let constant { term; _ } = match term with Constant v -> Some v | Computed _ -> None
let missing = missing
let truthy = truthy

let names t =
  match t.term with
  | Computed { form = Root; _ } -> Some []
  | Computed { form = Along (names, Computed { form = Root; _ }); _ } -> Some names
  | _ -> None

(* what comes to an object is not always written as one: a [$let] can *)
let parts t =
  match (t.term, t.spec) with
  | Computed { form = Object parts; _ }, Document ((name, _) :: _ as specs) when not (Bson.is_operator_key name) ->
    Some (List.map2 (fun (name, term) (_, spec) -> (name, { t with term; spec })) parts specs)
  | _ -> None

let paths = Reads.paths
let reads t = paths t.spec
let fields e = Option.map Path.tops (paths e)
