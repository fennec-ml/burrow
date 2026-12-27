open Query

type level = Off | Moderate | Strict
type action = Error | Warn | Error_and_log
(* A database has many of them, and most are asked nothing: so what is stored is compiled when the first document is judged. *)
type t = { options : Bson.t; rule : (Bson.t * Matcher.t Once.t) option; level : level; action : action }

let levels = [ (Off, "off"); (Moderate, "moderate"); (Strict, "strict") ]
let actions = [ (Error, "error"); (Warn, "warn"); (Error_and_log, "errorAndLog") ]
let empty = Bson.Document []

let rec of_expression : Bson.t -> string list = function
  | Document l -> List.concat_map (fun (name, v) -> if name = "$literal" then [] else name :: of_expression v) l
  | Array l -> List.concat_map of_expression l
  | _ -> []

let rec operators (rule : Bson.t) =
  let one (name, v) =
    match (name, v) with
    | ("$and" | "$or" | "$nor"), Bson.Array l -> List.concat_map operators l
    | ("$not" | "$elemMatch"), v -> operators v
    | "$expr", v -> of_expression v
    | name, _ when String.starts_with ~prefix:"$" name -> [ name ]
    | _, v -> operators v
  in
  match rule with Document l -> List.concat_map one l | _ -> []

(* Those that put documents in an order, need an index, run a program or throw dice say nothing about one document by itself. *)
let compile ?collation rule =
  let refuse = function
    | "$near" | "$nearSphere" | "$geoNear" -> Matcher.refuse_order ()
    | ("$where" | "$text") as name -> Refused.refuse 2 "%s is not allowed in this context" name
    | "$function" -> Refused.refuse 4660800 "$function cannot be used inside a validator."
    | "$rand" | "$sampleRate" -> Refused.refuse 3040500 "$rand not allowed inside collection validators"
    | _ -> ()
  in
  List.iter refuse (operators rule);
  Matcher.compile ~vars:{ Vars.none with collation } rule

let ready ?collation rule = (rule, Once.make (fun () -> compile ?collation rule))

let stored d =
  let given name = match Bson.get d name with None | Some Bson.Null -> None | v -> v in
  let rule = match given "validator" with Some rule when rule <> empty -> Some rule | _ -> None in
  let fields = [ ("validator", rule); ("validationLevel", given "validationLevel"); ("validationAction", given "validationAction") ] in
  match List.filter_map (fun (name, v) -> Option.map (fun v -> (name, v)) v) fields with
  | [] -> None
  | fields ->
    let options = Bson.Document fields in
    let named names field ~usual = Option.fold ~none:usual ~some:fst (List.find_opt (fun (_, name) -> Bson.get_string options field = Some name) names) in
    Some
      { options; rule = Option.map ready rule; level = named levels "validationLevel" ~usual:Strict;
        action = named actions "validationAction" ~usual:Error }

let check t = Option.iter (fun (_, rule) -> ignore (Once.get rule)) t.rule
let of_options d = let t = stored d in Option.iter check t; t

let make ?(level = Strict) ?(action = Error) rule =
  let level = if level = Strict then [] else [ ("validationLevel", Bson.str (List.assoc level levels)) ] in
  let action = if action = Error then [] else [ ("validationAction", Bson.str (List.assoc action actions)) ] in
  stored (Bson.Document (("validator", rule) :: (level @ action)))

let%fixture refused n f = Hunt_unit.check_raises (Printf.sprintf "refused with %d" n) (function Refused.Refused (m, _) -> m = n | _ -> false) f

let%test_unit "a rule is about one document by itself" =
  let expr e = Bson.doc [ ("$expr", e) ] in
  let wrong n rule = refused n (fun () -> check (Option.get (make rule))) in
  wrong 5626500 (Bson.doc [ ("a", Bson.doc [ ("$near", Bson.array [ Bson.int 0; Bson.int 0 ]) ]) ]);
  wrong 2 (Bson.doc [ ("$or", Bson.array [ Bson.doc [ ("$where", Bson.str "true") ] ]) ]);
  wrong 3040500 (Bson.doc [ ("$sampleRate", Float 0.5) ]);
  wrong 3040500 (expr (Bson.doc [ ("$lt", Bson.array [ Bson.doc [ ("$rand", Bson.doc []) ]; Bson.int 1 ]) ]));
  Hunt_unit.check "a word is not an operator" (make (expr (Bson.doc [ ("$eq", Bson.array [ Bson.str "$a"; Bson.doc [ ("$literal", Bson.doc [ ("$rand", Bson.int 1) ]) ] ]) ])) <> None)

let collated collation t =
  if Option.is_none collation then t else { t with rule = Option.map (fun (rule, _) -> ready ?collation rule) t.rule }

let options t = t.options
let rule t = Option.map fst t.rule
let is_told t = t.action <> Error
let takes_all t = t.action = Warn || t.level = Off

(* ---- changing them ------------------------------------------------------------------------------------ *)

let usual = [ ("validator", empty); ("validationLevel", Bson.String "strict"); ("validationAction", String "error") ]

let all t =
  let was = Option.fold ~none:empty ~some:options t in
  Bson.Document (List.map (fun (name, usual) -> (name, Option.value ~default:usual (Bson.get was name))) usual)

let changed t d =
  let given name = Bson.get d name in
  if List.for_all (fun (name, _) -> given name = None) usual then t
  else of_options (Document (List.map (fun (name, was) -> (name, Option.value ~default:was (given name))) (Bson.fields (all t))))

(* ---- what it lets through ----------------------------------------------------------------------------- *)

(* An expression that cannot be computed is not met. If the whole work was ended meanwhile, [Pace.now] says so again. *)
let meets rule doc = try Matcher.matches rule doc with Refused.Refused _ -> Pace.now (); false

type verdict = Fits | Taken | Not_taken

let judge t ?before doc =
  match t.rule with
  | Some (_, rule) when t.level <> Off && not (meets (Once.get rule) doc) ->
    let was_unfit () = match before with Some d -> not (meets (Once.get rule) d) | None -> false in
    if t.action = Warn || (t.level = Moderate && was_unfit ()) then Taken else Not_taken
  | _ -> Fits
