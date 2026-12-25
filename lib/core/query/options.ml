open Refused

type t = { stage : string; fields : (string * Bson.t) list; null_is_none : bool }
type 'a reader = t -> string -> 'a option

let read ?(wrong = 14) ?(unknown = 40415) stage known (spec : Bson.t) =
  match spec with
  | Document fields ->
    List.iter (fun (name, _) -> if not (List.exists (String.equal name) known) then refuse unknown "%s has no option '%s'" stage name) fields;
    { stage; fields; null_is_none = unknown = 40415 }
  | _ -> refuse wrong "%s must be given an object, not %s" stage (Schema.type_name spec)

let any o name = Bson.field name o.fields

let typed expected f ?(wrong = 14) o name =
  match any o name with
  | None -> None
  | Some Null when o.null_is_none -> None
  | Some v -> ( match f v with Some _ as found -> found | None -> refuse wrong "%s: '%s' must be %s, not %s" o.stage name expected (Schema.type_name v))

let string ?wrong = typed "a string" (function Bson.String s -> Some s | _ -> None) ?wrong
let bool ?wrong = typed "true or false" (function Bson.Bool b -> Some b | _ -> None) ?wrong
let number ?wrong = typed "a number" (fun v -> if Num.is_number v then Some v else None) ?wrong
let document ?wrong = typed "an object" (function Bson.Document _ as v -> Some v | _ -> None) ?wrong
let list ?wrong = typed "an array" (function Bson.Array l -> Some l | _ -> None) ?wrong
let path ?wrong o name = Option.map Path.names (string ?wrong o name)

let need ?(missing = 40414) reader o name =
  match reader o name with Some v -> v | None -> refuse missing "%s needs '%s'" o.stage name

let paths o name =
  let path = function Bson.String path -> Some path | Null when o.null_is_none -> None | _ -> refuse 14 "%s: '%s' must be strings" o.stage name in
  List.filter_map path (Option.value ~default:[] (list o name))

let at_paths paths =
  List.fold_left (fun spec path -> Path.put (Path.names path) (Bson.String ("$" ^ path)) spec) (Bson.Document []) paths

let selector ?vars spec =
  let t = Matcher.compile ?vars spec in
  Matcher.check_unordered t;
  t

let constant ?vars code e =
  let compiled = Expr.compile ?vars e in
  (match Expr.fields e with Some [] -> () | _ -> refuse code "%s must be a constant" (Bson.to_string e));
  Expr.run compiled (Document [])

let check_collection stage name =
  if name = "" || name.[0] = '.' then refuse 73 "%s: '%s' is no name for a collection" stage name

(* Every path begins at CURRENT, whether that is said or not. *)
let mentions vars v =
  let is_there name = Option.is_some (Vars.find vars name) in
  let rec go : Bson.t -> bool = function
    | String s -> String.starts_with ~prefix:"$$" s && is_there (Path.top (String.sub s 2 (String.length s - 2)))
    | Array l -> List.exists go l
    | Document fields -> List.exists (fun (_, v) -> go v) fields
    | _ -> false
  in
  is_there "CURRENT" || go v

let rec has names : Bson.t -> bool = function
  | Array l -> List.exists (has names) l
  | Document fields -> List.exists (fun (name, v) -> List.mem name names || has names v) fields
  | _ -> false

let is_steady spec = not (has [ "$rand"; "$sample"; "$sampleRate"; "$createObjectId"; "$createUUID" ] spec)
let looks_beside = has [ "$meta" ]
let calls_functions = has [ "$function"; "$accumulator" ]
let is_the_same spec = is_steady spec && not (calls_functions spec)

type lets = { named : (string * Bson.t ref) list; bind : Bson.t -> unit }

let lets ?(vars = Vars.none) given =
  (* the rules for the names are those of $let *)
  let compile = Expr.compile ~vars ~late:true in
  ignore (compile (Document [ ("$let", Document [ ("vars", given); ("in", Null) ]) ]));
  let lets = List.map (fun (name, e) -> ((name, ref Bson.Null), compile e)) (Bson.fields given) in
  { named = List.map fst lets; bind = (fun doc -> List.iter (fun ((_, value), e) -> value := Expr.run e doc) lets) }
