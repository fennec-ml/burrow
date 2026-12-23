open Refused

type t = { stage : string; fields : (string * Bson.t) list }
type 'a reader = t -> string -> 'a option

let read ?(wrong = 14) ?(unknown = 40415) stage known (spec : Bson.t) =
  match spec with
  | Document fields ->
    List.iter (fun (name, _) -> if not (List.mem name known) then refuse unknown "%s has no option '%s'" stage name) fields;
    { stage; fields }
  | _ -> refuse wrong "%s must be given an object, not %s" stage (Schema.type_name spec)

let any o name = Bson.field name o.fields

let typed expected f ?(wrong = 14) o name =
  let check v = match f v with Some _ as found -> found | None -> refuse wrong "%s: '%s' must be %s, not %s" o.stage name expected (Schema.type_name v) in
  Option.bind (any o name) check

let string ?wrong = typed "a string" (function Bson.String s -> Some s | _ -> None) ?wrong
let bool ?wrong = typed "true or false" (function Bson.Bool b -> Some b | _ -> None) ?wrong
let number ?wrong = typed "a number" (fun v -> if Num.is_number v then Some v else None) ?wrong
let document ?wrong = typed "an object" (function Bson.Document _ as v -> Some v | _ -> None) ?wrong
let list ?wrong = typed "an array" (function Bson.Array l -> Some l | _ -> None) ?wrong
let path ?wrong o name = Option.map Path.names (string ?wrong o name)

let need ?(missing = 40414) reader o name =
  match reader o name with Some v -> v | None -> refuse missing "%s needs '%s'" o.stage name

let paths o name =
  let path = function Bson.String path -> path | _ -> refuse 14 "%s: '%s' must be strings" o.stage name in
  List.map path (Option.value ~default:[] (list o name))

let at_paths paths =
  List.fold_left (fun spec path -> Path.put (Path.names path) (Bson.String ("$" ^ path)) spec) (Bson.Document []) paths

let selector ?vars spec =
  let t = Matcher.compile ?vars spec in
  if Option.is_some (Matcher.near t) then refuse 5626500 "$geoNear, $near and $nearSphere are not allowed in this context";
  t

let constant ?vars code e =
  if Expr.fields e <> Some [] then refuse code "%s must be a constant" (Bson.to_string e);
  Expr.run (Expr.compile ?vars e) (Document [])

let rec mentions names (v : Bson.t) =
  match v with
  | String s -> String.starts_with ~prefix:"$$" s && List.mem (Path.top (String.sub s 2 (String.length s - 2))) names
  | Array l -> List.exists (mentions names) l
  | Document fields -> List.exists (fun (_, v) -> mentions names v) fields
  | _ -> false

let or_null reader o name = if any o name = Some Bson.Null then None else reader o name

type lets = { vars : Expr.vars; bind : Bson.t -> unit }

let lets ?(vars = []) given =
  (* the rules for the names are those of $let *)
  ignore (Expr.compile ~vars (Document [ ("$let", Document [ ("vars", given); ("in", Null) ]) ]));
  let lets = List.map (fun (name, e) -> ((name, ref Bson.Null), Expr.compile ~vars e)) (Bson.fields given) in
  { vars = List.map fst lets; bind = (fun doc -> List.iter (fun ((_, value), e) -> value := Expr.run e doc) lets) }
