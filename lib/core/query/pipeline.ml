type host = {
  run : vars:Vars.t -> string -> ?asked:string list -> Bson.t list -> t -> Flow.sink -> unit;
  indexes : string -> Key.spec list;
  view : string -> Bson.t list;
  pace : (unit -> unit) option;
}

and kind =
  | Near of (host -> asked:Bson.t list -> Bson.t)
  | Match of Bson.t list
  | Sort of (int option -> Flow.stage)
  | Ordering
  | Skip of int
  | Limit of int
  | Change of Projection.copied option
  | Join of { at : string; flow : asked:string list option -> host -> Flow.stage }
  | Union of (asked:string list option -> host -> Flow.stage)
  | Unwind
  | Other

and stage = {
  name : string;
  spec : Bson.t;
  kind : kind;
  reads : string list option;
  keeps : string -> bool;
  flow : host -> Flow.stage;
}

and t = stage list

let everything = Bson.Document []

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
    | [], _ -> Matcher.paths matcher
    | exprs, others ->
      Option.bind (Expr.paths (Array exprs)) (fun paths -> Option.map (List.append paths) (Matcher.paths (Options.selector ?vars (together others))))
  in
  { name = "$match"; spec; kind = Match conditions; reads; keeps = Fun.const true; flow = (fun _ -> Flow.filter (Matcher.matches matcher)) }

(* ---- what they read ------------------------------------------------------------------------- *)

let rec others stages = List.concat_map read_by stages

and read_by : Bson.t -> string list = function
  | Document [ (("$lookup" | "$graphLookup"), spec) ] -> Option.to_list (Bson.get_string spec "from") @ within spec
  | Document [ ("$unionWith", String name) ] -> [ name ]
  | Document [ ("$unionWith", spec) ] -> Option.to_list (Bson.get_string spec "coll") @ within spec
  | Document [ ("$facet", Document facets) ] -> List.concat_map (function _, Bson.Array stages -> others stages | _ -> []) facets
  | _ -> []

and within spec = others (Option.value ~default:[] (Bson.get_list spec "pipeline"))

let rec are_steady host stages = List.for_all Options.is_steady stages && List.for_all (fun name -> are_steady host (host.view name)) (others stages)

(* ---- the order ---------------------------------------------------------------------------------- *)

let all_stay stage = function None -> false | Some paths -> List.for_all (fun path -> stage.keeps (Path.top path)) paths

(* The field with their distance, if they come from near to far. *)
let rec by_distance = function
  | { kind = Match _ | Skip _ | Limit _; _ } :: before -> by_distance before
  | { name = "$geoNear"; kind = Change _; spec; _ } :: _ -> Bson.get_string spec "distanceField"
  | _ -> None

(* What there is to do for one who sorts these by their distance first: only those that are equally far away have to be put in an order. But
   if there can be a document that no sort takes, all have to be looked at: neither the distance nor the _id is an array. *)
let sorted_already stage before =
  let order fields = Sorter.compile (Bson.Document fields) in
  match (by_distance before, Bson.fields stage.spec) with
  | Some distance, ((field, up) as first) :: others when field = distance && Bson.as_float up = Some 1. ->
    if others = [] then Some []
    else if not (Sorter.takes_all (order (List.remove_assoc "_id" others))) then None
    else
      let by = order [ first ] in
      let runs = Flow.runs (fun a b -> Sorter.compare by a b = 0) (Sorter.sort (Sorter.compile stage.spec)) in
      Some [ { stage with kind = Sort (Fun.const runs); flow = Fun.const runs } ]
  | _ -> None

(* [before] has the last stage first. *)
let rec add ?vars stage before =
  match (stage.kind, before) with
  | (Skip _ | Limit _), ({ kind = Change _ | Join _; _ } as previous) :: rest -> previous :: add ?vars stage rest
  | (Sort _ | Ordering), { name = "$sort"; _ } :: rest -> add ?vars stage rest
  | Sort _, ({ kind = Join _ | Unwind; _ } as previous) :: rest when all_stay previous stage.reads -> previous :: add ?vars stage rest
  | Sort _, _ -> Option.value (sorted_already stage before) ~default:[ stage ] @ before
  | Match conditions, { kind = Match earlier; _ } :: rest -> add ?vars (matching ?vars (earlier @ conditions)) rest
  | Match conditions, ({ kind = Change _ | Join _ | Unwind | Sort _; _ } as previous) :: rest -> (
    match List.partition (fun condition -> all_stay previous (matching ?vars [ condition ]).reads) conditions with
    | [], _ -> stage :: before
    | free, [] -> previous :: add ?vars (matching ?vars free) rest
    | free, bound -> matching ?vars bound :: previous :: add ?vars (matching ?vars free) rest)
  | _ -> stage :: before

let arrange ?vars stages = List.rev (List.fold_left (fun before stage -> add ?vars stage before) [] stages)

(* ---- what is asked for ------------------------------------------------------------------------------ *)

let fields ?asked t =
  let rec go paths = function
    | { reads = None; _ } :: _ -> None
    | { reads = Some more; keeps; _ } :: rest ->
      let paths = more @ paths in
      (* no stage can speak of a field without a name *)
      if keeps "" then go paths rest else Some paths
    | [] -> Option.map (List.append paths) asked
  in
  Option.map Path.tops (go [] t)

(* Which fields the stages ask for of the documents that lie at a path. A number behind it is an element or a field, who knows. *)
let rec asked_at path t =
  let below = path ^ "." in
  let field other =
    let rest = Path.top (String.sub other (String.length below) (String.length other - String.length below)) in
    if Path.has_number (Path.parse rest) then None else Some rest
  in
  let is_below other = String.starts_with ~prefix:below other && other <> Path.length_of path and is_above other = String.starts_with ~prefix:(other ^ ".") below in
  match t with
  | [] | { reads = None; _ } :: _ -> None
  | ({ reads = Some paths; _ } as stage) :: rest -> (
    (* what it takes apart, it does not look at *)
    let paths = match stage.kind with Unwind -> List.filter (Fun.negate is_above) paths | _ -> paths in
    let goes_on = match stage.kind with Unwind -> true | _ -> stage.keeps "" && stage.keeps (Path.top path) in
    let here = List.map field (List.filter is_below paths) in
    if List.exists is_above paths || List.mem None here then None
    else
      let here = List.filter_map Fun.id here in
      if goes_on then Option.map (List.append here) (asked_at path rest) else Some here)

(* ---- running it ------------------------------------------------------------------------------------- *)

(* how many documents the stages behind an order can want *)
let rec wanted = function
  | { kind = Skip n; _ } :: rest -> Option.map (Num.sum n) (wanted rest)
  | { kind = Limit n; _ } :: rest -> Some (Option.fold ~none:n ~some:(Int.min n) (wanted rest))
  | _ -> None

let paced pace flow (out : Flow.sink) : Flow.sink = flow { out with Flow.push = (fun doc -> pace (); out.push doc) }

let rec flows t host =
  match t with
  | [] -> []
  | stage :: rest ->
    let flow =
      match stage.kind with
      | Sort first -> first (wanted rest)
      | Join { at; flow } -> flow ~asked:(asked_at at rest) host
      | Union flow -> flow ~asked:(fields rest) host
      | _ -> stage.flow host
    in
    Option.fold ~none:flow ~some:(fun pace -> paced pace flow) host.pace :: flows rest host

let flow t host = Flow.compose (flows t host)

let meeting ~vars conditions stages = if conditions = [] then stages else matching ~vars conditions :: stages
let over host docs ~vars ?asked:_ conditions stages out = Flow.feed (docs ()) (flow (meeting ~vars conditions stages) host out)

let among documents =
  let rec host = { run = (fun ~vars name -> let docs = documents name in over host (fun () -> docs) ~vars); indexes = Fun.const []; view = Fun.const []; pace = None } in
  host

let rec nobody = { run = (fun ~vars _ -> over nobody (fun () -> Seq.empty) ~vars); indexes = (fun _ -> []); view = (fun _ -> []); pace = None }

(* ---- for who has the documents --------------------------------------------------------------------------- *)

type find = { selector : Bson.t; sort : Bson.t; skip : int; limit : int option }

(* what a first stage [Near] looks for, or nothing, and the others *)
let first host t =
  let rec asked = function
    | { kind = Match _; _ } :: rest -> asked rest
    | { kind = Change _; _ } :: { kind = Match conditions; _ } :: _ -> conditions
    | _ -> []
  in
  match t with { kind = Near find; _ } :: rest -> ([ find host ~asked:(asked rest) ], rest) | _ -> ([], t)

let split host ?(conditions = []) t =
  let rec window find = function
    | { kind = Skip n; _ } :: rest when find.limit = None -> window { find with skip = Num.sum find.skip n } rest
    | { kind = Limit n; _ } :: rest ->
      (* no more than can be counted together with what is skipped *)
      let most = Option.value ~default:(max_int - find.skip) find.limit in
      window { find with limit = Some (Int.min n most) } rest
    | rest -> (find, rest)
  in
  let near, t = first host t in
  let own, rest = match t with { kind = Match own; _ } :: rest -> (own, rest) | rest -> ([], rest) in
  let selector = together (near @ conditions @ own) in
  let sort, rest = match rest with { name = "$sort"; spec; _ } :: rest -> (spec, rest) | rest -> (everything, rest) in
  window { selector; sort; skip = 0; limit = None } rest
