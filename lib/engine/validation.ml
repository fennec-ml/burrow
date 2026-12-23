open Query

type level = Off | Moderate | Strict
type action = Error | Warn | Error_and_log
type t = { options : Bson.t; rule : (Bson.t * Matcher.t) option; level : level; action : action }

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
let compile rule =
  let refuse = function
    | "$near" | "$nearSphere" | "$geoNear" ->
      Refused.refuse 5626500
        "$geoNear, $near, and $nearSphere are not allowed in this context, as these operators require sorting geospatial data. If you do not need sort, consider using $geoWithin instead."
    | ("$where" | "$text") as name -> Refused.refuse 2 "%s is not allowed in this context" name
    | "$function" -> Refused.refuse 4660800 "$function cannot be used inside a validator."
    | "$rand" | "$sampleRate" -> Refused.refuse 3040500 "$rand not allowed inside collection validators"
    | _ -> ()
  in
  List.iter refuse (operators rule);
  Matcher.compile rule

let of_options d =
  let given name = match Bson.get d name with None | Some Bson.Null -> None | v -> v in
  let rule = match given "validator" with Some rule when rule <> empty -> Some rule | _ -> None in
  let fields = [ ("validator", rule); ("validationLevel", given "validationLevel"); ("validationAction", given "validationAction") ] in
  match List.filter_map (fun (name, v) -> Option.map (fun v -> (name, v)) v) fields with
  | [] -> None
  | fields ->
    let options = Bson.Document fields in
    let named names field ~usual = Option.fold ~none:usual ~some:fst (List.find_opt (fun (_, name) -> Bson.get_string options field = Some name) names) in
    Some
      { options; rule = Option.map (fun rule -> (rule, compile rule)) rule; level = named levels "validationLevel" ~usual:Strict;
        action = named actions "validationAction" ~usual:Error }

let make ?(level = Strict) ?(action = Error) rule =
  let level = if level = Strict then [] else [ ("validationLevel", Bson.str (List.assoc level levels)) ] in
  let action = if action = Error then [] else [ ("validationAction", Bson.str (List.assoc action actions)) ] in
  of_options (Bson.Document (("validator", rule) :: (level @ action)))

let options t = t.options

let beside kind rule =
  let rule = Option.fold ~none:[] ~some:(fun t -> Bson.fields t.options) rule and own = Kind.options kind in
  Bson.Document (match kind with Capped _ -> own @ rule | Ordinary | View _ | Clustered _ | Series _ -> rule @ own)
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
  | Some (_, rule) when t.level <> Off && not (meets rule doc) ->
    let was_unfit () = match before with Some d -> not (meets rule d) | None -> false in
    if t.action = Warn || (t.level = Moderate && was_unfit ()) then Taken else Not_taken
  | _ -> Fits
