open Query

type level = Off | Moderate | Strict
type t = { options : Bson.t; rule : (Bson.t * Matcher.t) option; level : level; warns : bool }

let names = [ (Off, "off"); (Moderate, "moderate"); (Strict, "strict") ]
let empty = Bson.Document []

let rec operators (rule : Bson.t) =
  let one (name, v) =
    match (name, v) with
    | ("$and" | "$or" | "$nor"), Bson.Array l -> List.concat_map operators l
    | ("$not" | "$elemMatch"), v -> operators v
    | name, _ when String.starts_with ~prefix:"$" name -> [ name ]
    | _, v -> operators v
  in
  match rule with Document l -> List.concat_map one l | _ -> []

(* Those that put documents in an order, need an index or run a program say nothing about one document by itself. *)
let compile ?collation rule =
  let refuse = function
    | "$near" | "$nearSphere" | "$geoNear" ->
      Refused.refuse 5626500
        "$geoNear, $near, and $nearSphere are not allowed in this context, as these operators require sorting geospatial data. If you do not need sort, consider using $geoWithin instead."
    | ("$where" | "$text") as name -> Refused.refuse 2 "%s is not allowed in this context" name
    | _ -> ()
  in
  List.iter refuse (operators rule);
  Matcher.compile ~vars:{ Vars.none with collation } rule

let of_options d =
  let given name = match Bson.get d name with None | Some Bson.Null -> None | v -> v in
  let rule = match given "validator" with Some rule when rule <> empty -> Some rule | _ -> None in
  let fields = [ ("validator", rule); ("validationLevel", given "validationLevel"); ("validationAction", given "validationAction") ] in
  match List.filter_map (fun (name, v) -> Option.map (fun v -> (name, v)) v) fields with
  | [] -> None
  | fields ->
    let options = Bson.Document fields in
    let level = List.find_opt (fun (_, name) -> Bson.get_string options "validationLevel" = Some name) names in
    Some
      { options; rule = Option.map (fun rule -> (rule, compile rule)) rule; level = Option.fold ~none:Strict ~some:fst level;
        warns = Bson.get_string options "validationAction" = Some "warn" }

let make ?(level = Strict) rule =
  let level = if level = Strict then [] else [ ("validationLevel", Bson.str (List.assoc level names)) ] in
  of_options (Bson.Document ((("validator", rule) :: level)))

let collated collation t =
  if Option.is_none collation then t else { t with rule = Option.map (fun (rule, _) -> (rule, compile ?collation rule)) t.rule }

let options t = t.options
let rule t = Option.map fst t.rule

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

let takes t ?before doc =
  match t.rule with
  | None -> true
  | Some _ when t.warns || t.level = Off -> true
  | Some (_, m) -> Matcher.matches m doc || (t.level = Moderate && match before with Some d -> not (Matcher.matches m d) | None -> false)
