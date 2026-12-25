type host = {
  run : vars:Vars.t -> string -> ?asked:string list -> Bson.t list -> t -> Flow.sink -> unit;
  by_value : vars:Vars.t -> string -> at:string -> ?asked:string list -> Bson.t list -> by_value option;
  indexes : string -> Key.spec list;
  view : string -> Bson.t list;
  pace : (unit -> unit) option;
}

and by_value = { at_once : unit -> int; find : Bson.t list list -> Bson.t list option list }

and kind =
  | Near of (host -> asked:Bson.t list -> Bson.t)
  | Match of { conditions : Bson.t list; asks : Matcher.t }
  | Sort of (int option -> Flow.stage)
  | Ordering
  | Skip of int
  | Limit of int
  | Change of Stage.how option
  | Join of { at : string; flow : asked:string list option -> host -> Flow.stage }
  | Union of { flow : asked:string list option -> host -> Flow.stage; meeting : (Bson.t list -> stage) option }
  | Sample of int
  | Unwind of Stage.unwinding
  | Group of Group.t
  | Facet of (string * t) list
  | Other

and stage = {
  name : string;
  spec : Bson.t;
  kind : kind;
  reads : string list option;
  fate : string -> Projection.fate;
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
  { name = "$match"; spec; kind = Match { conditions; asks = matcher }; reads = Matcher.paths matcher; fate = Fun.const Projection.Stays;
    flow = (fun _ -> Flow.filter (Matcher.matches matcher)) }

(* ---- what they read ------------------------------------------------------------------------- *)

let inside : Bson.t -> (string option * Bson.t list) list =
  let pipeline spec = Option.value ~default:[] (Bson.get_list spec "pipeline") in
  function
  | Document [ (("$lookup" | "$graphLookup"), spec) ] -> [ (Bson.get_string spec "from", pipeline spec) ]
  | Document [ ("$unionWith", String name) ] -> [ (Some name, []) ]
  | Document [ ("$unionWith", spec) ] -> [ (Bson.get_string spec "coll", pipeline spec) ]
  | Document [ ("$facet", Document facets) ] -> List.map (fun (_, stages) -> (None, match stages with Bson.Array l -> l | _ -> [])) facets
  | _ -> []

let rec others stages = List.concat_map (fun (name, stages) -> Option.to_list name @ others stages) (List.concat_map inside stages)

let rec are_steady host stages = List.for_all Options.is_steady stages && List.for_all (fun name -> are_steady host (host.view name)) (others stages)

(* ---- the order ---------------------------------------------------------------------------------- *)

let put ?(changes = []) sets =
  let changes = Path.tops sets @ changes in
  fun path : Projection.fate -> if List.mem path sets then Goes else if List.exists (Path.meets path) changes then Changes else Stays

let all_stay stage = Option.fold ~none:false ~some:(List.for_all (fun path -> stage.fate path = Projection.Stays))

let behind n s = String.sub s n (String.length s - n)

(* The path that a value had which has only got another name here, or the same once more. *)
let named_before ?(vars = Vars.none) { name; spec; _ } path =
  let in_ made path =
    let top = Path.top path in
    (* of two with this name the last one counts *)
    match List.fold_left (fun last (name, v) -> if String.equal name top then Some v else last) None (Bson.fields made) with
    | Some (String s) when String.length s > 1 && s.[0] = '$' && s.[1] <> '$' && not (String.contains s '.') ->
      Some (behind 1 s ^ behind (String.length top) path)
    | _ -> None
  in
  match (name, Bson.get spec "_id") with
  | _ when Option.is_some (Vars.find vars "CURRENT") -> None
  | "$group", Some (Document ((part, _) :: _) as id) when String.starts_with ~prefix:"_id." path && not (Bson.is_operator_key part) -> in_ id (behind 4 path)
  | ("$project" | "$set" | "$addFields" | "$group"), _ -> in_ spec path
  | _ -> None

(* Whether it says the same of all that are one key, as 1 and 1.0 are, and of what has none: that is null behind the group, as it is to a comparison. *)
let rec is_of_keys : Bson.t -> bool = function
  | Regex _ -> false
  | Document ((op, _) :: _ as all) when Bson.is_operator_key op ->
    let compares : string * Bson.t -> bool = function
      | ("$eq" | "$ne" | "$gt" | "$gte" | "$lt" | "$lte"), _ -> true
      | ("$in" | "$nin"), Array l -> List.for_all (function Bson.Regex _ -> false | _ -> true) l
      | "$not", v -> is_of_keys v
      | _ -> false
    in
    List.for_all compares all
  | _ -> true

(* What a condition asks of the documents before a stage, if it can be asked of them. Who draws by chance does so where that was written: behind an
   [$unwind] those are elements, and not documents. *)
let rec asked_before ?vars stage (condition : Bson.t) : Bson.t option =
  let is_group = match stage.kind with Group _ -> true | _ -> false in
  let each conditions =
    let asked = List.filter_map (asked_before ?vars stage) conditions in
    if List.compare_lengths asked conditions = 0 then Some asked else None
  in
  if (not is_group) && all_stay stage (matching ?vars [ condition ]).reads && Options.is_steady condition then Some condition
  else
    match condition with
    | Document [ (("$and" | "$or" | "$nor") as op, Array l) ] -> Option.map (fun l -> Bson.Document [ (op, Array l) ]) (each l)
    | Document [ (path, asked) ] ->
      if is_group && not (is_of_keys asked) then None else Option.map (fun name -> Bson.Document [ (name, asked) ]) (named_before ?vars stage path)
    | Document fields -> Option.map together (each (List.map (fun field -> Bson.Document [ field ]) fields))
    | _ -> None

(* Of a document a [$redact] takes away objects within it, and nothing else becomes another value. So what asks for a value that is no object is true of the
   whole if it is of the rest. Only the number of an element can be another one. *)
let rec stays_true : Bson.t -> bool = function
  | Document fields -> List.for_all still_there fields
  | _ -> false

and still_there : string * Bson.t -> bool = function
  | ("$and" | "$or"), Array l -> List.for_all stays_true l
  | path, asked -> (not (Bson.is_operator_key path || Path.has_number (Path.parse path))) && asks_for_value asked

and asks_for_value : Bson.t -> bool =
  let is_value : Bson.t -> bool = function String _ | Int _ | Int64 _ | Float _ | Decimal128 _ | Date _ | Bool _ | Object_id _ -> true | _ -> false in
  function
  | Document (_ :: _ as all) ->
    List.for_all (function ("$eq" | "$gt" | "$gte" | "$lt" | "$lte"), v -> is_value v | "$in", Bson.Array l -> List.for_all is_value l | _ -> false) all
  | v -> is_value v

(* The field with their distance, if they come from near to far. *)
let rec by_distance = function
  | { kind = Match _ | Skip _ | Limit _; _ } :: before -> by_distance before
  | { name = "$geoNear"; kind = Change _; spec; _ } :: _ -> Bson.get_string spec "distanceField"
  | _ -> None

(* What there is to do for one who sorts these by their distance first: only those that are equally far away have to be put in an order. But
   if there can be a document that no sort takes, all have to be looked at: neither the distance nor the _id is an array. *)
let sorted_already ?vars stage before =
  let order fields = Sorter.compile ?vars (Bson.Document fields) in
  match (by_distance before, Bson.fields stage.spec) with
  | Some distance, ((field, up) as first) :: others when field = distance && Bson.as_float up = Some 1. ->
    if others = [] then Some []
    else if not (Sorter.takes_all (order (List.remove_assoc "_id" others))) then None
    else
      let by = order [ first ] in
      let runs = Flow.runs (fun a b -> Sorter.compare by a b = 0) (Sorter.sort (Sorter.compile ?vars stage.spec)) in
      Some [ { stage with kind = Sort (Fun.const runs); flow = Fun.const runs } ]
  | _ -> None

(* [before] has the last stage first. *)
let rec add ?vars stage before =
  match (stage.kind, before) with
  | (Skip _ | Limit _), ({ kind = Change _ | Join _; _ } as previous) :: rest -> previous :: add ?vars stage rest
  | (Sort _ | Ordering), { name = "$sort"; _ } :: rest -> add ?vars stage rest
  | Sort _, ({ kind = Join _ | Unwind _; _ } as previous) :: rest when all_stay previous stage.reads -> previous :: add ?vars stage rest
  | Sort _, _ -> Option.value (sorted_already ?vars stage before) ~default:[ stage ] @ before
  | Match { conditions; _ }, { kind = Match earlier; _ } :: rest -> add ?vars (matching ?vars (earlier.conditions @ conditions)) rest
  | Match { conditions; _ }, ({ kind = Change _ | Join _ | Unwind _ | Sort _ | Group _; _ } as previous) :: rest -> (
    let free condition = Option.fold ~none:(Either.Right condition) ~some:Either.left (asked_before ?vars previous condition) in
    match List.partition_map free conditions with
    | [], _ -> stage :: before
    | free, [] -> previous :: add ?vars (matching ?vars free) rest
    | free, bound -> matching ?vars bound :: previous :: add ?vars (matching ?vars free) rest)
  | Match { conditions; _ }, ({ kind = Union { meeting = Some meeting; _ }; _ }) :: rest -> (
    (* what lies beside a document is another thing there *)
    match List.partition (fun condition -> Options.(is_steady condition && not (looks_beside condition))) conditions with
    | [], _ -> stage :: before
    | free, [] -> meeting free :: add ?vars (matching ?vars free) rest
    | free, bound -> matching ?vars bound :: meeting free :: add ?vars (matching ?vars free) rest)
  | Match { conditions; _ }, ({ name = "$redact"; _ } as previous) :: rest -> (
    let is_asked condition = List.exists (function { kind = Match { conditions; _ }; _ } -> List.mem condition conditions | _ -> false) rest in
    match List.filter (fun condition -> stays_true condition && not (is_asked condition)) conditions with
    | [] -> stage :: before
    | asked -> stage :: previous :: add ?vars (matching ?vars asked) rest)
  | _ -> stage :: before

let arrange ?vars stages = List.rev (List.fold_left (fun before stage -> add ?vars stage before) [] stages)

(* ---- what is asked for ------------------------------------------------------------------------------ *)

(* What is asked of a field that a stage has made says of the document only whether it had one, for then it is in the place of that. And behind an [$unwind]
   the kind of what was an array is that of an element. *)
let paths ?asked t =
  let rec go read paths = function
    | [] -> Option.map (fun asked -> List.rev_append (List.rev_map read asked) paths) asked
    | { reads = None; _ } :: _ -> None
    | { reads = Some more; fate; kind; _ } :: rest ->
      let paths = List.rev_append (List.rev_map read more) paths in
      let before path =
        let top = Path.top path in
        if fate top = Goes then Path.kind_of top else read (match kind with Unwind { at; _ } when path = Path.kind_of at -> at | _ -> path)
      in
      (* no stage can speak of a field without a name *)
      if fate "" = Stays then go before paths rest else Some paths
  in
  Option.map (List.sort_uniq String.compare) (go Fun.id [] t)

(* What the stages ask for of the documents that lie at a path, until that goes. A number behind it is an element or a field, who knows. *)
let asked_at at t =
  let below = at ^ "." in
  let is_above path = String.starts_with ~prefix:(path ^ ".") below and is_below path = String.starts_with ~prefix:below path && path <> Path.kind_of at in
  let inside = behind (String.length below) in
  let is_number path = Path.(has_number (parse (top path))) in
  let of_all paths =
    let here = List.map inside (List.filter is_below paths) in
    if List.exists is_above paths || List.exists is_number here then None else Some here
  in
  let rec until before = function
    | [] -> paths (List.rev before)
    | stage :: _ when stage.fate (Path.top at) = Goes -> paths ~asked:[] (List.rev (stage :: before))
    | stage :: rest -> until (stage :: before) rest
  in
  Option.bind (until [] t) of_all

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
      | Union { flow; _ } -> flow ~asked:(paths rest) host
      | _ -> stage.flow host
    in
    Option.fold ~none:flow ~some:(fun pace -> paced pace flow) host.pace :: flows rest host

let flow t host = Flow.compose (flows t host)

let meeting ~vars conditions stages = if conditions = [] then stages else matching ~vars conditions :: stages
let over host docs ~vars ?asked:_ conditions stages out = Flow.feed (docs ()) (flow (meeting ~vars conditions stages) host out)

let each_alone ~vars:_ _ ~at:_ ?asked:_ _ = None

let among documents =
  let rec host =
    { run = (fun ~vars name -> let docs = documents name in over host (fun () -> docs) ~vars);
      by_value = each_alone;
      indexes = Fun.const [];
      view = Fun.const [];
      pace = None }
  in
  host

let nobody = among (Fun.const Seq.empty)

(* ---- for who has the documents --------------------------------------------------------------------------- *)

type find = { selector : Bson.t; sort : Bson.t; skip : int; limit : int option }

(* what a first stage [Near] looks for, or nothing, and the others *)
let first host t =
  let rec asked = function
    | { kind = Match _; _ } :: rest -> asked rest
    | { kind = Change _; _ } :: { kind = Match { conditions; _ }; _ } :: _ -> conditions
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
  let own, rest = match t with { kind = Match own; _ } :: rest -> (own.conditions, rest) | rest -> ([], rest) in
  let selector = together (near @ conditions @ own) in
  let sort, rest = match rest with { name = "$sort"; spec; _ } :: rest -> (spec, rest) | rest -> (everything, rest) in
  window { selector; sort; skip = 0; limit = None } rest
