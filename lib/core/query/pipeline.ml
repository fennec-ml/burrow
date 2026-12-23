type host = { read : string -> Bson.t -> Bson.t Seq.t; indexes : string -> Key.spec list; pace : (unit -> unit) option }

type kind =
  | Near of (host -> asked:Bson.t list -> Bson.t)
  | Match of Bson.t list
  | Sort of (int option -> Flow.stage)
  | Ordering
  | Skip of int
  | Limit of int
  | Change
  | Join
  | Unwind
  | Other

type stage = {
  name : string;
  spec : Bson.t;
  kind : kind;
  reads : string list option;
  keeps : string -> bool;
  flow : host -> Flow.stage;
}

type t = stage list

let nobody = { read = (fun _ _ -> Seq.empty); indexes = Fun.const []; pace = None }
let everything = Bson.Document []
let plus a b = if a > max_int - b then max_int else a + b

(* ---- conditions ---------------------------------------------------------------------------- *)

let rec conditions (selector : Bson.t) =
  let part = function "$and", Bson.Array l -> List.concat_map conditions l | field -> [ Bson.Document [ field ] ] in
  List.concat_map part (Bson.fields selector)

let together conditions : Bson.t =
  let fields = List.concat_map Bson.fields conditions in
  let names = List.map fst fields in
  if List.compare_lengths (List.sort_uniq String.compare names) names = 0 then Document fields else Document [ ("$and", Array conditions) ]

let matching ?vars conditions =
  let spec = together conditions in
  let matcher = Options.selector ?vars spec in
  let reads =
    match List.partition_map (function Bson.Document [ ("$expr", e) ] -> Left e | condition -> Right condition) conditions with
    | [], _ -> Matcher.fields matcher
    | exprs, others ->
      Option.bind (Expr.fields (Array exprs)) (fun names -> Option.map (List.append names) (Matcher.fields (Options.selector ?vars (together others))))
  in
  { name = "$match"; spec; kind = Match conditions; reads; keeps = Fun.const true; flow = (fun _ -> Flow.filter (Matcher.matches matcher)) }

(* ---- the order ---------------------------------------------------------------------------------- *)

let all_stay stage = function None -> false | Some names -> List.for_all stage.keeps names

(* The field with their distance, if they come from near to far. *)
let rec by_distance = function
  | { kind = Match _ | Skip _ | Limit _; _ } :: before -> by_distance before
  | { name = "$geoNear"; kind = Change; spec; _ } :: _ -> Bson.get_string spec "distanceField"
  | _ -> None

(* What there is to do for one who sorts these by their distance first: only those that are equally far away have to be put in an order. But
   if there can be a document that no sort takes, all have to be looked at: neither the distance nor the _id is an array. *)
let sorted_already stage before =
  let sort = Sorter.compile stage.spec in
  let of_fields l = Sorter.compile (Bson.Document (List.map (fun (name, direction) -> (name, Bson.Int direction)) l)) in
  match (by_distance before, Sorter.fields sort) with
  | Some distance, [ (field, 1) ] when field = distance -> Some []
  | Some distance, ((field, 1) as first) :: others when field = distance && Sorter.takes_all (of_fields (List.remove_assoc "_id" others)) ->
    let first = of_fields [ first ] in
    let runs = Flow.runs (fun a b -> Sorter.compare first a b = 0) (Sorter.sort sort) in
    Some [ { stage with kind = Sort (Fun.const runs); flow = Fun.const runs } ]
  | _ -> None

(* [before] has the last stage first. *)
let rec add ?vars stage before =
  match (stage.kind, before) with
  | (Skip _ | Limit _), ({ kind = Change | Join; _ } as previous) :: rest -> previous :: add ?vars stage rest
  | (Sort _ | Ordering), { name = "$sort"; _ } :: rest -> add ?vars stage rest
  | Sort _, ({ kind = Join | Unwind; _ } as previous) :: rest when all_stay previous stage.reads -> previous :: add ?vars stage rest
  | Sort _, _ -> Option.value (sorted_already stage before) ~default:[ stage ] @ before
  | Match conditions, { kind = Match earlier; _ } :: rest -> add ?vars (matching ?vars (earlier @ conditions)) rest
  | Match conditions, ({ kind = Change | Join | Unwind | Sort _; _ } as previous) :: rest -> (
    match List.partition (fun condition -> all_stay previous (matching ?vars [ condition ]).reads) conditions with
    | [], _ -> stage :: before
    | free, [] -> previous :: add ?vars (matching ?vars free) rest
    | free, bound -> matching ?vars bound :: previous :: add ?vars (matching ?vars free) rest)
  | _ -> stage :: before

let arrange ?vars stages = List.rev (List.fold_left (fun before stage -> add ?vars stage before) [] stages)

(* ---- running it ------------------------------------------------------------------------------------- *)

(* how many documents the stages behind an order can want *)
let rec wanted = function
  | { kind = Skip n; _ } :: rest -> Option.map (plus n) (wanted rest)
  | { kind = Limit n; _ } :: rest -> Some (Option.fold ~none:n ~some:(Int.min n) (wanted rest))
  | _ -> None

let paced pace flow (out : Flow.sink) : Flow.sink = flow { out with Flow.push = (fun doc -> pace (); out.push doc) }

let rec flows t host =
  match t with
  | [] -> []
  | stage :: rest ->
    let flow = match stage.kind with Sort first -> first (wanted rest) | _ -> stage.flow host in
    Option.fold ~none:flow ~some:(fun pace -> paced pace flow) host.pace :: flows rest host

let flow t host = Flow.compose (flows t host)

(* ---- for who has the documents --------------------------------------------------------------------------- *)

type find = { selector : Bson.t; sort : Bson.t; skip : int; limit : int option }

let first t =
  let rec asked = function
    | { kind = Match _; _ } :: rest -> asked rest
    | { kind = Change; _ } :: { kind = Match conditions; _ } :: _ -> conditions
    | _ -> []
  in
  match t with { kind = Near find; _ } :: rest -> ((fun host -> [ find host ~asked:(asked rest) ]), rest) | _ -> (Fun.const [], t)

let split t =
  let rec window find = function
    | { kind = Skip n; _ } :: rest when find.limit = None -> window { find with skip = plus find.skip n } rest
    | { kind = Limit n; _ } :: rest ->
      (* no more than can be counted together with what is skipped *)
      let most = Option.value ~default:(max_int - find.skip) find.limit in
      window { find with limit = Some (Int.min n most) } rest
    | rest -> (find, rest)
  in
  let near, t = first t in
  let conditions, rest = match t with { kind = Match conditions; _ } :: rest -> (conditions, rest) | rest -> ([], rest) in
  let selector = together (near nobody @ conditions) in
  let sort, rest = match rest with { name = "$sort"; spec; _ } :: rest -> (spec, rest) | rest -> (everything, rest) in
  window { selector; sort; skip = 0; limit = None } rest

let fields t =
  let rec go names = function
    | [] | { reads = None; _ } :: _ -> None
    | { reads = Some more; keeps; _ } :: rest ->
      let names = List.sort_uniq String.compare (more @ names) in
      (* no stage can speak of a field without a name *)
      if keeps "" then go names rest else Some names
  in
  go [] t
