open Refused

let missing = Fold.missing
let nothing = Fold.nothing
let or_null = Fold.or_null

type env = { root : Bson.t; slots : Bson.t array; mutable turns : int }

type t = Constant of Bson.t | Computed of { form : form; run : env -> Bson.t }

and form =
  | Other
  | Always of Bson.t
  | Root
  | Cell of Bson.t ref
  | Slot of int
  | Along of string list * t
  | Operator of string * t list
  | Named of string * (string * t) list
  | Object of (string * t) list
  | Elements of t list
  | Let of (int * t) list * t
  | Loop of string * int * t list
  | Between of t * Bson.t array * Bson.t option

type frame = { mutable size : int; mutable failed : exn option; mutable used : t list }
type scope = { vars : Vars.t; locals : (string * t) list; depth : int; late : bool; frame : frame; build : scope -> Bson.t -> t }
type call = { op : string; arg : Bson.t; scope : scope }

let kind v = if v == missing then "missing" else Schema.type_name v
let bool b = Bson.Bool b
let str s = Bson.String s
let int n = Bson.Int n
let sign n = int (if n < 0 then -1 else if n > 0 then 1 else 0)

let truthy v =
  match (v : Bson.t) with
  | Bool b -> b
  | Null -> false
  | Int n -> n <> 0
  | Int64 n -> n <> 0L
  | Float f -> f <> 0.
  | Decimal128 _ -> Decimal.(compare (Bson.decimal v) zero) <> 0
  | v -> v != missing

(* an [int] has 32 bits in JavaScript, where the upper half of what a timestamp counts is negative *)
let unsigned n = Int64.logand (Int64.of_int n) 0xffffffffL

(* what MongoDB takes for a time, in milliseconds *)
let instant : Bson.t -> int64 option = function
  | Date ms -> Some ms
  | Timestamp { t; _ } -> Some (Int64.mul (unsigned t) 1000L)
  | Object_id s -> Some (Int64.mul (Int64.of_int32 (Int32.of_string ("0x" ^ String.sub s 0 8))) 1000L)
  | _ -> None

(* missing is below null, and MinKey below both *)
let compare a b =
  if a == b then 0
  else if a == missing then if b == Bson.Min_key then 1 else -1
  else if b == missing then if a == Bson.Min_key then -1 else 1
  else Bson.compare a b

(* why an argument is refused: what the operator needs, and what it is given *)
let needs code op what v = refuse code "%s needs %s, not %s" op what (if Num.is_number v then Bson.to_string v else kind v)
let elements code op : Bson.t -> Bson.t list = function Array l -> l | v -> needs code op "an array" v

(* a number for a place or a size: [code] if it is none, and the next one if it is not whole or has more than 32 bits *)
let small code op what v = match Num.to_int32 v with Some n -> n | None -> needs (if Num.is_number v then code + 1 else code) op what v

(* ---- how large a value may get -------------------------------------------------- *)

let room = 100 * 1024 * 1024

let rec spend op left (v : Bson.t) =
  let left = left - 16 in
  let left =
    match v with
    | String s | Symbol s | Code s | Binary { data = s; _ } -> left - String.length s
    | Array l -> spend_elements op left l
    | Document d -> spend_fields op left d
    | _ -> left
  in
  if left < 0 then refuse 146 "%s would use too much memory and cannot spill" op;
  left

(* others go on after some thousand elements *)
and spend_elements op left = function
  | [] -> left
  | v :: rest ->
    if left land 0xffff < 16 then Pace.now ();
    spend_elements op (spend op left v) rest

and spend_fields op left = function [] -> left | (name, v) :: rest -> spend_fields op (spend op (left - String.length name) v) rest

let check_text n = if n >= Limits.largest then refuse 10334 "text too large: %d bytes" n

(* ---- constants --------------------------------------------------------------- *)

let opaque run = Computed { form = Other; run }
let[@inline] value env = function Constant v -> v | Computed { run; _ } -> run env
let is_constant = function Constant _ -> true | Computed _ -> false

let joined code op env =
  List.concat_map (fun t -> match value env t with v when nothing v -> raise_notrace Exit | v -> elements code op v)

(* for each computation one of its own: several domains may read a query at the same time, and each counts its turns *)
let nowhere () = { root = missing; slots = [||]; turns = 0 }

let turn env =
  env.turns <- env.turns + 1;
  Pace.at env.turns

(* If there are more than a few, others go on between them, for each can go through as much as there is in a document. *)
let in_turn t = opaque (fun env -> turn env; value env t)
let many terms = if Wide.few terms then terms else List.map in_turn terms

(* [f], worked out once if it only needs constants. If it fails it does so whenever somebody asks. *)
let prepared terms f =
  if List.for_all is_constant terms then
    match f (nowhere ()) with
    | result -> fun _ -> result
    | exception ((Refused _ | Exit) as e) ->
      (* it may be that the work is to end, which says nothing about the expression *)
      Pace.now ();
      fun _ -> raise_notrace e
  else f

(* MongoDB computes most of what is constant before it looks at a document, and refuses the whole query if that fails: also where
   the value would never be needed. *)
let fixed c terms = (not c.scope.late) && List.for_all is_constant terms

let once c terms f =
  let run = prepared terms f in
  if fixed c terms && c.scope.frame.failed = None then
    (match run (nowhere ()) with _ -> () | exception Exit -> () | exception (Refused _ as e) -> c.scope.frame.failed <- Some e);
  run

let combine ?form c terms f =
  let run = once c terms f in
  if fixed c terms then Constant (try run (nowhere ()) with Refused _ -> missing)
  else Computed { form = (match form with Some form -> form | None -> Operator (c.op, terms)); run }

let combine_parts c parts f = combine ~form:(Named (c.op, parts)) c (List.map snd parts) f

let map ?form c f a =
  match a with
  | Constant v -> combine ~form:Other c [] (fun _ -> f v)
  | Computed { run; _ } -> Computed { form = (match form with Some form -> form | None -> Operator (c.op, [ a ])); run = (fun env -> f (run env)) }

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
  | Constant v -> Constant (at (nowhere ()) names v)
  | Computed { run; _ } as t ->
    let along run = Computed { form = Along (names, t); run } in
    (match names with
     | [] -> t
     | [ name ] -> along (fun env -> match run env with Document d -> field name d | v -> at env names v)
     | _ -> along (fun env -> at env names (run env)))

(* ---- parts that may be dropped ------------------------------------------------- *)

type part = { term : t; failed : exn option; used : t list }

let apart c build e =
  let frame = c.scope.frame in
  let failed = frame.failed and used = frame.used in
  frame.failed <- None;
  frame.used <- [];
  let term = build e in
  let part = { term; failed = frame.failed; used = frame.used } in
  frame.failed <- failed;
  frame.used <- used;
  part

let keep_error c part = if c.scope.frame.failed = None then c.scope.frame.failed <- part.failed

let keep c part =
  keep_error c part;
  c.scope.frame.used <- part.used @ c.scope.frame.used;
  part.term

(* ---- arguments -------------------------------------------------------------------- *)

let build c e = c.scope.build c.scope e

(* Some operators leave what they are given as it is, and what is constant in it is computed when they ask for it. *)
let late c = { c with scope = { c.scope with late = true } }
let at_once c = { c with scope = { c.scope with late = false } }

let arguments c = match c.arg with Array l -> l | e -> [ e ]
let all c = List.map (build c) (arguments c)
let exactly c n l = refuse 16020 "Expression %s takes exactly %d arguments. %d were passed in." c.op n (List.length l)
let one c = match all c with [ a ] -> a | l -> exactly c 1 l
let two c = match all c with [ a; b ] -> (a, b) | l -> exactly c 2 l
let three c = match all c with [ a; b; d ] -> (a, b, d) | l -> exactly c 3 l

let between least most c =
  let l = all c in
  let n = List.length l in
  if n < least || n > most then refuse 28667 "Expression %s takes at least %d arguments, and at most %d, but %d were passed in." c.op least most n;
  l

let as_long (v : Bson.t) =
  match (Num.to_long v, v) with
  | Some n, _ -> n
  | None, Float _ -> needs 31109 "a long" "a number that fits" v
  | None, _ -> Int64.min_int

let unary f c = map c (f c.op) (one c)
let unary_or_null f = unary (fun op v -> if nothing v then Bson.Null else f op v)

let of_two ?form c f (a, b) =
  let form = match form with Some form -> form | None -> Operator (c.op, [ a; b ]) in
  match (a, b) with
  | Computed { run; _ }, Constant b -> Computed { form; run = (fun env -> f (run env) b) }
  | _ -> combine ~form c [ a; b ] (fun env -> let a = value env a in f a (value env b))

let binary f c = of_two c (f c.op) (two c)
let binary_or_null f = binary (fun op a b -> if nothing a || nothing b then Bson.Null else f op a b)

let collation c = c.scope.vars.collation
let seen c a = if Option.is_none (collation c) then a else map ~form:Other c (Fold.seen (collation c)) a
let compared f c = let a, b = two c in of_two ~form:(Operator (c.op, [ a; b ])) c (f c.op) (seen c a, seen c b)

type order = As_written | From_the_left | In_order | In_any_order

let nary order f c =
  let order = if c.scope.late then As_written else order in
  let fold terms = let all = many terms in combine c terms (fun env -> f c.op env all) in
  let rec packed run = function
    | (Constant _ as t) :: rest -> packed (t :: run) rest
    | rest -> (
      let front = match run with [] | [ _ ] -> run | _ -> [ fold (List.rev run) ] in
      match rest with t :: more when order <> From_the_left -> front @ (t :: packed [] more) | _ -> front @ rest)
  in
  let rec terms c =
    let several : Bson.t -> t list = function
      | Document [ (op, (Array (_ :: _ :: _) as arg)) ] when op = c.op && (order = In_order || order = In_any_order) -> terms { c with arg }
      | e -> [ build c e ]
    in
    let all = List.concat_map several (arguments c) in
    if List.for_all is_constant all then [ fold all ]
    else
      match order with
      | As_written -> all
      | From_the_left | In_order -> packed [] all
      | In_any_order -> let constants, others = List.partition is_constant all in packed [] (others @ constants)
  in
  match terms c with
  | [ (Constant _ as t) ] -> t
  | terms -> let all = many terms in Computed { form = Operator (c.op, terms); run = (fun env -> f c.op env all) }

let part = List.assoc_opt
let get = List.assoc
let need c code name parts = match part name parts with Some a -> a | None -> refuse code "%s needs '%s'" c.op name

let rec last_ones = function
  | [] -> []
  | (name, _) :: rest when List.mem_assoc name rest -> last_ones rest
  | part :: rest -> part :: last_ones rest

(* What is given by name is read in the order it is written in, and of what is given twice the last one counts. Those that look for what
   they need before they read anything have an order of their own. *)
let named_by ?needed read c ~not_object ~unknown names =
  let check (name, _) = if not (List.mem name names) then refuse unknown "%s has no '%s'" c.op name in
  match (c.arg, needed) with
  | Document parts, None -> last_ones (List.map (fun (name, e) -> check (name, e); (name, read name e)) parts)
  | Document parts, Some needed ->
    List.iter check parts;
    let parts = last_ones parts in
    List.iter (fun (code, name) -> ignore (need c code name parts)) needed;
    List.filter_map (fun name -> Option.map (fun e -> (name, read name e)) (part name parts)) names
  | v, _ -> needs not_object c.op "an object" v

let named ?needed c = named_by ?needed (fun _ -> build c) c
let unread ?(needed = []) c = named_by ~needed (fun _ e -> e) c
let part_or default name parts = Option.value ~default:(Constant default) (part name parts)

(* ---- variables ---------------------------------------------------------------------- *)

(* Names of MongoDB's own variables begin with a capital. One of them can be given another value. *)
let check_name ?(own = false) name =
  let letter = function 'a' .. 'z' | 'A' .. 'Z' | '\128' .. '\255' -> true | _ -> false in
  if name = "" then refuse 9 "empty variable names are not allowed";
  if not (letter name.[0] && (own || name = "CURRENT" || name.[0] < 'A' || name.[0] > 'Z')) then
    refuse 9 "'%s' starts with an invalid character for a user variable name" name;
  let check c =
    if not (letter c || (c >= '0' && c <= '9') || c = '_') then refuse 9 "'%s' contains an invalid character for a variable name: '%c'" name c
  in
  String.iter check name

type variable = { slot : int; term : t }

let bind scope name =
  let slot = scope.depth in
  scope.frame.size <- max scope.frame.size (slot + 1);
  let term = Computed { form = Slot slot; run = (fun env -> env.slots.(slot)) } in
  ({ scope with locals = (name, term) :: scope.locals; depth = slot + 1 }, { slot; term })

let slot variable = variable.slot
let is_used c variable = List.memq variable.term c.scope.frame.used
let assign env variable v = env.slots.(variable.slot) <- v
let current env variable = env.slots.(variable.slot)

(* ---- searching -------------------------------------------------------------------------- *)

(* where a search in a string or an array begins and ends, if it is told *)
let bounds c ~wrong ~negative env terms =
  let bound which t =
    let v = value env t in
    match Num.to_int32 v with
    | Some n when n >= 0 -> n
    | Some _ -> needs negative c.op which v
    | None -> needs wrong c.op which v
  in
  match terms with
  | [] -> (0, max_int)
  | [ from ] -> (bound "a place to begin at" from, max_int)
  | from :: until :: _ -> let from = bound "a place to begin at" from in (from, bound "a place to end at" until)
