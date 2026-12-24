open Refused
open Pipeline

type stage = Pipeline.stage

type host = Pipeline.host = {
  run : vars:Vars.t -> string -> ?asked:string list -> Bson.t list -> Pipeline.t -> Flow.sink -> unit;
  indexes : string -> Key.spec list;
  view : string -> Bson.t list;
  pace : (unit -> unit) option;
}

type find = Pipeline.find = { selector : Bson.t; sort : Bson.t; skip : int; limit : int option }

(* Where a pipeline stands: the variables it is given, the stages that it is inside of, the innermost first, the indexes of the
   collection that it reads, and whether somebody asks for a score before the first [$redact], for MongoDB does not look any further for that. *)
type place = { vars : Vars.t; inside : string list; indexes : host -> Key.spec list; asked : bool }

let part spec option = Option.value ~default:everything (Bson.get spec option)

(* the paths that an option gives *)
let named spec option =
  match part spec option with
  | String path -> [ path ]
  | Array l -> List.filter_map (function Bson.String path -> Some path | _ -> None) l
  | v -> List.map fst (Bson.fields v)

(* ---- $facet ------------------------------------------------------------------------------------- *)

(* Every document goes to all the pipelines, as long as one of them wants more. *)
let facet parts host (out : Flow.sink) : Flow.sink =
  let start (name, pipeline) =
    let found = ref [] in
    let sink = flow pipeline host { Flow.push = (fun doc -> found := Scored.bare doc :: !found; true); finish = ignore } in
    (sink, ref true, fun () -> (name, Bson.Array (List.rev !found)))
  in
  let parts = List.map start parts in
  let push doc =
    List.iter (fun ((sink : Flow.sink), wants, _) -> if !wants then wants := sink.push doc) parts;
    List.exists (fun (_, wants, _) -> !wants) parts
  in
  let finish () =
    List.iter (fun ((sink : Flow.sink), _, _) -> sink.finish ()) parts;
    ignore (out.push (List.fold_left (fun doc (_, _, result) -> let name, docs = result () in Path.put [ name ] docs doc) everything parts));
    out.finish ()
  in
  { push; finish }

let facets compile (spec : Bson.t) =
  let facet (name, stages) =
    (* the rules for the names are those of an object *)
    ignore (Expr.compile (Document [ (name, Null) ]));
    match stages with
    | Bson.Array stages when List.for_all (function Bson.Document _ -> true | _ -> false) stages -> (name, compile stages)
    | Array _ -> refuse 40171 "elements of arrays in $facet spec must be objects, %s has another" name
    | _ -> refuse 40170 "arguments to $facet must be arrays, %s is type %s" name (Schema.type_name stages)
  in
  match spec with Document (_ :: _ as facets) -> List.map facet facets | _ -> refuse 40169 "the $facet specification must be a non-empty object"

(* ---- scores --------------------------------------------------------------------------------------- *)

let begins_with_text = function ("$match", spec) :: _ -> Text_index.is_asked_in spec | _ -> false
let rec asked_first = function [] | ("$redact", _) :: _ -> false | (_, spec) :: rest -> Scored.is_asked spec || asked_first rest

let without_score =
  { name = "$unset"; spec = Bson.str Scored.field; kind = Change None; reads = Some []; fate = Fun.const Projection.Stays; flow = Fun.const (Flow.map Scored.bare) }

(* ---- every stage ----------------------------------------------------------------------------------- *)

let limit v =
  match Num.to_int64 v with
  | Some 0L -> refuse 15958 "the limit must be positive"
  | Some n when n > 0L -> Num.clamp n
  | _ -> refuse 5107201 "invalid argument to $limit stage: %s" (Bson.to_string v)

(* A key that has to be computed is computed before the sorting, which then does not follow at once on the order before it. *)
let has_order spec =
  match part spec "partitionBy" with
  | by when Expr.fields by = Some [] -> named spec "sortBy" <> []
  | String _ -> true
  | _ -> false

let skip v = match Num.to_int64 v with Some n when n >= 0L -> Num.clamp n | _ -> refuse 5107200 "invalid argument to $skip stage: %s" (Bson.to_string v)

let rec read place name (spec : Bson.t) : Pipeline.t =
  let vars = place.vars in
  let compile ~vars ~inside ?from stages =
    let indexes (host : host) = Option.fold ~none:[] ~some:host.indexes from in
    compile { place with vars = (if inside = "$facet" then vars else { vars with meta = Unknown }); inside = inside :: place.inside; indexes } stages
  in
  let stage ?(kind = Other) ?(sets = []) ?(changes = []) reads flow =
    let tops = Path.tops (sets @ changes) in
    let fate name : Projection.fate = if List.mem name sets then Goes else if List.mem name tops then Changes else Stays in
    { name; spec; kind; reads; fate; flow }
  in
  let join reads flow =
    let sets = named spec "as" in
    stage ~kind:(Join { at = List.hd sets; flow }) ~sets reads (flow ~asked:None)
  in
  let gives_others ?kind reads flow = { (stage ?kind reads flow) with fate = Fun.const Projection.Goes } in
  match Stage.change ~vars name spec with
  | Some { how; fate; reads } -> [ { (stage ~kind:(Change (Some how)) reads (Fun.const (Flow.map (Stage.apply how)))) with fate } ]
  | None -> (
    match name with
    | "$match" -> ( match spec with Document _ -> [ matching ~vars (conditions spec) ] | _ -> refuse 15959 "the match filter must be an expression in an object")
    | "$sort" ->
      let fields, sorted = Stage.sort ~vars spec in
      [ stage ~kind:(Sort sorted) (Some fields) (Fun.const (sorted None)) ]
    | "$skip" -> let n = skip spec in [ stage ~kind:(Skip n) (Some []) (Fun.const (Flow.skip n)) ]
    | "$limit" -> let n = limit spec in [ stage ~kind:(Limit n) (Some []) (Fun.const (Flow.limit n)) ]
    | "$sample" -> [ stage (Some []) (Fun.const (Stage.sample spec)) ]
    | "$redact" -> [ stage (Expr.paths spec) (Fun.const (Stage.redact ~vars ~asked:place.asked spec)) ]
    | "$unwind" ->
      let flow = Stage.unwind spec in
      let at = List.hd (Option.get (Expr.paths spec)) in
      [ stage ~kind:(Unwind at) ~sets:(named spec "includeArrayIndex") ~changes:[ at ] (Some [ Path.kind_of at ]) (Fun.const flow) ]
    | "$count" -> [ gives_others (Some []) (Fun.const (Stage.count spec)) ]
    | "$group" -> let group = Group.compile ~vars spec in [ gives_others ~kind:(Group group) (Expr.paths spec) (Fun.const (Group.flow group)) ]
    | "$sortByCount" -> read place "$group" (Group.by_count spec) @ read place "$sort" (Bson.doc [ ("count", Int (-1)) ])
    | "$bucket" ->
      (* a mongod groups by one of two engines, with a number each, and in these it is always the older one *)
      let without = if List.mem "$facet" place.inside || List.mem "$lookup" place.inside then 40066 else 7158303 in
      [ gives_others (Expr.paths spec) (Fun.const (Group.bucket ~vars ~without spec)) ]
    | "$bucketAuto" -> [ gives_others (Expr.paths spec) (Fun.const (Group.bucket_auto ~vars spec)) ]
    | "$setWindowFields" ->
      let flow = Window.set_fields ~vars spec in
      [ stage ~kind:(if has_order spec then Ordering else Other) ~sets:(named spec "output") (Expr.paths spec) (Fun.const flow) ]
    | "$fill" -> List.concat_map (fun (name, spec) -> read place name spec) (Window.fill ~vars spec)
    | "$densify" ->
      let flow = Densify.densify ~vars spec and paths = named spec "field" @ named spec "partitionByFields" in
      [ stage ~kind:Ordering ~changes:paths (Some paths) (Fun.const flow) ]
    | "$geoNear" -> Nearby.stages ~vars ~indexes:place.indexes spec
    | "$lookup" ->
      let flow = Join.lookup { vars; compile } spec in
      [ join (Option.map (List.append (named spec "localField")) (Expr.paths (part spec "let"))) flow ]
    | "$graphLookup" ->
      let flow = Join.graph { vars; compile } spec in
      [ join (Expr.paths (part spec "startWith")) flow ]
    | "$unionWith" ->
      let flow = Join.union { vars; compile } spec in
      [ stage ~kind:(Union flow) (Some []) (flow ~asked:None) ]
    | "$facet" ->
      let facets = facets (compile ~vars ~inside:name) spec in
      let also names (_, pipeline) = Option.bind names (fun names -> Option.map (List.append names) (paths pipeline)) in
      [ gives_others (List.fold_left also (Some []) facets) (facet facets) ]
    | "$out" | "$merge" -> ignore (Output.read ~vars name spec); []
    | "$documents" | "$collStats" | "$indexStats" | "$planCacheStats" | "$changeStream" | "$changeStreamSplitLargeEvent" -> []
    | "$currentOp" | "$listSessions" | "$listLocalSessions" | "$queryStats" | "$querySettings" -> refuse 73 "%s is not about a collection" name
    | _ -> refuse 31082 "%s needs a search index, and those are a part of MongoDB Atlas" name)

(* ---- where they may stand -------------------------------------------------------------------------------- *)

and check place ~last i (name, spec) =
  match (name, place.inside) with
  | "$match", _ when i > 0 && Text_index.is_asked_in spec -> Text_index.not_first ()
  | "$match", around when if Text_index.is_asked_in spec then List.mem "$facet" around else Scored.is_asked spec ->
    Scored.refuse "textScore"
  | ("$facet" | "$geoNear" | "$out" | "$merge" | "$documents" | "$collStats" | "$indexStats" | "$planCacheStats" | "$changeStream" | "$changeStreamSplitLargeEvent"), around
    when List.mem "$facet" around ->
    refuse 40600 "%s is not allowed to be used within a $facet stage" name
  | ("$out" | "$merge" | "$changeStream"), "$unionWith" :: _ -> refuse 31441 "%s is not allowed within a $unionWith's sub-pipeline" name
  | ("$out" | "$merge" | "$changeStream"), _ :: _ -> refuse 51047 "%s is not allowed within a $lookup's sub-pipeline" name
  | ("$out" | "$merge"), _ when i < last -> refuse 40601 "%s can only be the final stage in the pipeline" name
  | "$changeStream", _ when i > 0 -> refuse 40602 "%s is only valid as the first stage in a pipeline" name
  | "$changeStream", _ -> refuse 40573 "The $changeStream stage is only supported on replica sets"
  | "$changeStreamSplitLargeEvent", _ -> refuse 20 "%s can only be used in a $changeStream pipeline" name
  | "$geoNear", _ when i > 0 -> Nearby.not_first ()
  | ("$documents" | "$collStats" | "$indexStats" | "$planCacheStats"), _ ->
    if i > 0 then refuse 40602 "%s is only valid as the first stage in a pipeline." name;
    refuse 73 "%s has no documents of a collection to work on" name
  | _ -> ()

(* As MongoDB does it: first the names of all, then what each is given, and then where they stand. *)
and compile place specs =
  Stage.check_length specs;
  let specs = List.map Stage.of_spec specs in
  if List.compare_length_with (List.filter (( <> ) "$facet") place.inside) 20 > 0 then
    refuse 232 "Maximum number of nested sub-pipelines exceeded. Limit is 20";
  let scored = begins_with_text specs in
  let place = if scored then { place with vars = { place.vars with meta = Scores }; asked = asked_first specs } else place in
  let stages = List.concat_map (fun (name, spec) -> read place name spec) specs in
  List.iteri (check place ~last:(List.length specs - 1)) specs;
  let does_something = function { kind = Match { conditions = []; _ } | Skip 0; _ } -> false | _ -> true in
  arrange ~vars:place.vars (List.filter does_something stages)

(* ---- the whole --------------------------------------------------------------------------------------------- *)

(* What the stages are at is in them: the variables that a [$lookup] gives its pipeline, the root for a [$redact], what windows have found. So they are
   for one at a time, and who comes while they are [taken] has them read [anew]. For a part of a pipeline there is no such way: an engine asks for it, and
   reads the whole each time. *)
type t = {
  stages : Pipeline.t;
  output : Output.t option;
  scored : bool;
  asked : string list option;
  taken : bool Atomic.t;
  anew : (unit -> Pipeline.t) option;
}

let compile ?(vars = Vars.none) ?(indexes = []) specs =
  Limits.check_asked (Array specs);
  let vars = Expr.at_one_time vars in
  let read () = compile { vars; inside = []; indexes = Fun.const indexes; asked = false } specs in
  let stages = read () in
  let written name = Bson.field name (List.concat_map Bson.fields specs) in
  let output = List.find_map (fun name -> Option.map (Output.read ~vars name) (written name)) [ "$out"; "$merge" ] in
  let scored = List.exists Scored.is_asked specs && begins_with_text (List.map Stage.of_spec specs) in
  { stages; output; scored; asked = None; taken = Atomic.make false; anew = Some read }

let with_stages t stages = { t with stages; anew = None }

let part ?asked ?after ~vars stages =
  let stages = match after with None -> stages | Some (before, conditions) -> arrange ~vars (before.stages @ meeting ~vars conditions stages) in
  let asks_for_text = function { kind = Match { conditions; _ }; _ } :: _ -> List.exists Text_index.is_asked_in conditions | _ -> false in
  { stages; output = None; scored = asks_for_text stages; asked; taken = Atomic.make false; anew = None }

let nobody = nobody
let among = among
let others = others

let run ?most ?(host = nobody) ?into t docs =
  let through stages =
    let flow = flow (if t.scored then stages @ [ without_score ] else stages) host in
    match into with None -> Flow.run ?most flow docs | Some writing -> Flow.feed docs (flow writing); []
  in
  match t.anew with
  | None -> through t.stages
  | Some _ when Atomic.compare_and_set t.taken false true -> (
    let give_back () = Atomic.set t.taken false in
    match through t.stages with docs -> give_back (); docs | exception e -> give_back (); raise e)
  | Some read -> through (read ())

let output t = t.output
let scored t = t.scored
let split ?(host = nobody) ?conditions t = let find, stages = split host ?conditions t.stages in (find, with_stages t stages)
let paths t = Option.map (List.filter (( != ) Scored.field)) (paths ?asked:t.asked t.stages)
let fields t = Option.map Path.tops (paths t)
let is_empty t = t.stages = []

let copied t =
  match t.stages with
  | [ { kind = Change (Some (Fields p)); _ } ] when (not t.scored) && t.asked = None && Projection.copies p -> Some p
  | _ -> None

let is_near t = match t.stages with { kind = Near _; _ } :: _ -> true | _ -> false
let check_measurements ~is_measured t = match t.stages with { kind = Near _; spec; _ } :: _ -> Nearby.check_measurements ~is_measured spec | _ -> ()

(* The scores are not where the documents lie. *)
let grouping t =
  let rec go front = function
    | { kind = Group group; spec; _ } :: rest when not (Scored.is_asked spec) ->
      Option.map (fun grouping -> (List.rev front, grouping, with_stages t rest)) (Grouping.of_group group)
    | { name = "$count"; spec = String name; _ } :: rest -> Some (List.rev front, Grouping.of_count name, with_stages t rest)
    | ({ kind = Match _ | Change (Some _); _ } as stage) :: rest when not t.scored -> go (stage :: front) rest
    | _ -> None
  in
  go [] t.stages

let single t order =
  let sort = match Sorter.fields order with [] -> [ ("$natural", if Sorter.backwards order then -1 else 1) ] | fields -> fields in
  match t.stages with { kind = Group group; _ } :: _ -> Grouping.single ~sort group | _ -> None

(* This is how drivers count: one group of all documents, and nobody has to look at them for that. *)
let counting t =
  let from make rest = Some ((fun n -> if n = 0 then [] else [ make n ]), with_stages t rest) in
  match t.stages with
  | { name = "$count"; spec = String name; _ } :: rest -> from (fun n -> Bson.doc [ (name, Bson.int n) ]) rest
  | { kind = Group group; _ } :: rest -> (
    match Grouping.of_group group with
    | Some { id = Constant id; folds; names; _ } when List.for_all (fun fold -> Option.is_some (Grouping.count fold)) folds ->
      let each = List.combine names (List.filter_map Grouping.count folds) in
      from (fun n -> Bson.Document (("_id", id) :: List.map (fun (name, k) -> (name, Num.times (Bson.int n) (Bson.int k))) each)) rest
    | _ -> None)
  | _ -> None

let documents ?vars e = Join.documents ?vars e ()

let of_find ?(sort = Bson.Document []) ?(skip = 0) ?(limit = 0) ?(fields = Bson.Document []) selector =
  let stage name v ~wanted = if wanted then [ Bson.doc [ (name, v) ] ] else [] in
  let is_empty v = v = Bson.Document [] and natural = Bson.field "$natural" (Bson.fields sort) <> None in
  stage "$match" selector ~wanted:(not (is_empty selector))
  @ stage "$sort" sort ~wanted:(not (is_empty sort || natural))
  @ stage "$skip" (Bson.int skip) ~wanted:(skip > 0)
  @ stage "$limit" (Bson.int limit) ~wanted:(limit > 0)
  @ stage "$project" fields ~wanted:(not (is_empty fields))

let counted t =
  let counting stage =
    let n = ref 0 in
    let count flow (out : Flow.sink) = let into : Flow.sink = flow out in { into with push = (fun doc -> incr n; into.push doc) } in
    let kind =
      match stage.kind with
      | Sort sorted -> Sort (fun wanted -> count (sorted wanted))
      | Join { at; flow } -> Join { at; flow = (fun ~asked host -> count (flow ~asked host)) }
      | Union flow -> Union (fun ~asked host -> count (flow ~asked host))
      | kind -> kind
    in
    ((Bson.Document [ (stage.name, stage.spec) ], n), { stage with kind; flow = (fun host -> count (stage.flow host)) })
  in
  let counts, stages = List.split (List.map counting t.stages) in
  (counts, with_stages t stages)

let goes_one_by_one t = List.for_all (fun stage -> match stage.kind with Match _ | Change _ | Unwind _ -> true | _ -> stage.name = "$redact") t.stages
