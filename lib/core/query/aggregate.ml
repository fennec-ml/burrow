open Refused
open Pipeline

type stage = Pipeline.stage

type by_value = Pipeline.by_value = { at_once : unit -> int; find : Bson.t list list -> Bson.t list option list }

type host = Pipeline.host = {
  run : vars:Vars.t -> string -> ?asked:string list -> Bson.t list -> Pipeline.t -> Flow.sink -> unit;
  by_value : vars:Vars.t -> string -> at:string -> ?asked:string list -> Bson.t list -> by_value option;
  indexes : string -> Key.spec list;
  view : string -> Bson.t list;
  pace : (unit -> unit) option;
}

type find = Pipeline.find = { selector : Bson.t; sort : Bson.t; skip : int; limit : int option }

(* Where a pipeline or one of its stages stands: what it is read with, the stages that it is inside of, the innermost first, the collection that it reads and
   its indexes, what anybody asks for beside the fields, what of that a collection knows itself, the stages behind it, how many there are before it, and at
   which place one may be that has to be the first. *)
type place = {
  vars : Vars.t;
  inside : string list;
  from : string;
  indexes : host -> Key.spec list;
  wanted : string list;
  known : (string * Vars.known) list;
  later : Scored.stage list;
  at : int;
  first : int;
}

let part spec option = Option.value ~default:everything (Bson.get spec option)

(* the paths that an option gives *)
let named spec option =
  match part spec option with
  | String path -> [ path ]
  | Array l -> List.filter_map (function Bson.String path -> Some path | _ -> None) l
  | v -> List.map fst (Bson.fields v)

(* ---- $facet ------------------------------------------------------------------------------------- *)

let of_facets found = List.fold_left (fun doc (name, docs) -> Path.put [ name ] (Bson.Array docs) doc) everything found

(* what takes the documents, and what has come out when all are there *)
let started pipeline host =
  let found = ref [] in
  let sink = flow pipeline host { Flow.push = (fun doc -> found := doc :: !found; true); finish = ignore } in
  (sink.push, fun () -> sink.finish (); List.rev !found)

(* Every document goes to all the pipelines, as long as one of them wants more. *)
let through_all parts host (out : Flow.sink) : Flow.sink =
  let parts = List.map (fun (name, pipeline) -> let push, found = started pipeline host in (name, push, ref true, found)) parts in
  let push doc =
    List.iter (fun (_, push, wants, _) -> if !wants then wants := push doc) parts;
    List.exists (fun (_, _, wants, _) -> !wants) parts
  in
  let finish () =
    ignore (out.push (of_facets (List.map (fun (name, _, _, found) -> (name, found ())) parts)));
    out.finish ()
  in
  { push; finish }

let facet spec parts =
  let also names (_, pipeline) = Option.bind names (fun names -> Option.map (List.append names) (paths pipeline)) in
  { name = "$facet"; spec; kind = Facet parts; reads = List.fold_left also (Some []) parts; fate = Fun.const Projection.Goes; flow = through_all parts }

let read_facets compile (spec : Bson.t) =
  let facet (name, stages) =
    (* the rules for the names are those of an object *)
    ignore (Expr.compile (Document [ (name, Null) ]));
    match stages with
    | Bson.Array stages when List.for_all (function Bson.Document _ -> true | _ -> false) stages -> (name, compile stages)
    | Array _ -> refuse 40171 "elements of arrays in $facet spec must be objects, %s has another" name
    | _ -> refuse 40170 "arguments to $facet must be arrays, %s is type %s" name (Schema.type_name stages)
  in
  match spec with Document (_ :: _ as facets) -> List.map facet facets | _ -> refuse 40169 "the $facet specification must be a non-empty object"

(* ---- what lies beside the fields ------------------------------------------------------------------- *)

let bare =
  { name = "$unset"; spec = Bson.str Scored.field; kind = Change None; reads = Some []; fate = Fun.const Projection.Stays; flow = Fun.const (Flow.map Scored.bare) }

(* behind a $text whose score nobody needs, for who finds the documents does not know that *)
let unscored = { bare with spec = Bson.str "textScore" }

let begins_with_text = function { kind = Match { conditions; _ }; _ } :: _ -> List.exists Text_index.is_asked_in conditions | _ -> false
let needs_score stages = begins_with_text stages && not (List.memq unscored stages)

(* ---- the order they come in ----------------------------------------------------------------------- *)

(* A sum of fractions can have another last digit then, as it can by another index, and nobody promises an order of what is in a set. *)
let group_minds_order ~sorted (group : Group.t) =
  let is_same_in_any by_spelling : Grouping.fold -> bool = function
    | Sum _ | Average _ | Min _ | Max _ | Deviation_of_all _ | Deviation_of_some _ | Shares _ -> true
    | Add_to_set _ -> not by_spelling
    | First _ | Last _ | Push _ | Ranked _ | Other -> false
  in
  let by_spelling = sorted && Option.is_some group.collation in
  match Grouping.of_group group with
  | Some { id = Constant _; folds; _ } -> not (List.for_all (is_same_in_any by_spelling) folds)
  | Some { folds; _ } -> by_spelling || not (List.for_all (is_same_in_any false) folds)
  | None -> true

let is_by_fields spec = List.for_all (fun (name, by) -> name <> "$natural" && Num.is_number by) (Bson.fields spec)

(* An order by the fields that no document is refused for, and which nobody asks for. *)
let is_needless spec rest =
  let rec go = function
    | { kind = Match _ | Change _ | Join _ | Unwind _; _ } :: rest -> go rest
    | { kind = Group group; _ } :: _ -> not (group_minds_order ~sorted:true group)
    | { name = "$count"; _ } :: _ -> true
    | _ -> false
  in
  go rest && is_by_fields spec && Sorter.takes_all (Sorter.compile spec)

(* The first one of each group in an order is its least one, for which nobody has to sort them all. That can be computed for more documents, so it has to be
   something that never fails. Under a collation a group shows how the first one spells its key. *)
let ranked_group (order : Bson.t) (group : Group.t) : Bson.t option =
  let rec never_fails : Bson.t -> bool = function
    | String _ -> true
    | Document fields -> List.for_all (fun (name, v) -> (not (Bson.is_operator_key name)) && never_fails v) fields
    | _ -> false
  in
  let rec outputs (some : bool) made = function
    | [] -> if some then Some (Bson.Document (List.rev made)) else None
    | (("_id", _) as field) :: rest -> outputs some (field :: made) rest
    | (name, (Bson.Document [ (op, arg) ] as spec)) :: rest -> (
      let put op more input = if never_fails input then outputs true ((name, Bson.doc [ (op, Document (more @ [ ("sortBy", order); ("output", input) ])) ]) :: made) rest else None in
      match (op, arg) with
      | "$first", _ -> put "$top" [] arg
      | "$last", _ -> put "$bottom" [] arg
      | ("$firstN" | "$lastN"), Document ([ ("n", n); ("input", input) ] | [ ("input", input); ("n", n) ]) -> put (if op = "$firstN" then "$topN" else "$bottomN") [ ("n", n) ] input
      | ("$sum" | "$avg" | "$min" | "$max" | "$count" | "$stdDevPop" | "$stdDevSamp" | "$median" | "$percentile"), _ -> outputs some ((name, spec) :: made) rest
      | _ -> None)
    | _ -> None
  in
  if is_by_fields order && group.collation = None then outputs false [] (Bson.fields group.spec) else None

let rec without_needless_sorts ~vars stages =
  if not (List.exists is_sort stages) then stages
  else
    match stages with
    | stage :: rest when is_sort stage && is_needless stage.spec rest -> without_needless_sorts ~vars rest
    | ({ spec = order; _ } as stage) :: (({ name = "$group"; kind = Group in_order; _ } as group) :: rest as behind) when is_sort stage -> (
      match ranked_group order in_order with
      | Some spec ->
        let ranked = Group.compile ~vars spec in
        { group with spec; kind = Group ranked; reads = Expr.paths spec; flow = Fun.const (Group.flow ranked) } :: without_needless_sorts ~vars rest
      | None -> stage :: without_needless_sorts ~vars behind)
    | stage :: rest -> stage :: without_needless_sorts ~vars rest
    | [] -> []

and is_sort stage = match stage.kind with Sort _ -> true | _ -> false

(* ---- every stage ----------------------------------------------------------------------------------- *)

let number code name v =
  match Num.to_int64 v with
  | Some n when n >= 0L -> Num.clamp n
  | found ->
    let wanted = if not (Num.is_number v) then "a number in" else if found = None then "an integer" else "a non-negative number in" in
    refuse code "invalid argument to %s stage: Expected %s: %s: %s" name wanted name (Message.value v)

(* A key that has to be computed is computed before the sorting, which then does not follow at once on the order before it. *)
let has_order spec =
  match part spec "partitionBy" with
  | by when Expr.fields by = Some [] -> named spec "sortBy" <> []
  | String _ -> true
  | _ -> false

let rec read place name (spec : Bson.t) : Pipeline.t =
  let vars = place.vars in
  let fuse = compile in
  (* Without a collection they read what a [$documents] before them gives. Nothing that lies beside a document leaves such a pipeline, but for a union. *)
  let compile ~vars ~inside ?from stages =
    let in_facet = inside = "$facet" in
    let indexes (host : host) = Option.fold ~none:[] ~some:host.indexes from in
    let in_union = inside = "$unionWith" in
    let own = { place with vars = (if in_facet then vars else { vars with meta = place.known }); inside = inside :: place.inside; indexes; first = 0 } in
    let own = { own with later = (if in_union then Scored.for_both place.later else []) } in
    let own = if in_facet then { own with at = 0 } else { own with from = Option.value ~default:"" from; at = (if from = None then 1 else 0) } in
    let stages, known = compile own stages in
    Nearby.check_place ~behind:(own.at > 0) stages;
    if Scored.is_beside known && not (in_union && vars.meta <> []) then stages @ [ bare ] else stages
  in
  let stage ?(kind = Other) ?(sets = []) ?changes reads flow = { name; spec; kind; reads; fate = Pipeline.put ?changes sets; flow } in
  let join reads flow =
    let sets = named spec "as" in
    stage ~kind:(Join { at = List.hd sets; flow }) ~sets reads (flow ~asked:None)
  in
  let gives_others ?kind reads flow = { (stage ?kind reads flow) with fate = Fun.const Projection.Goes } in
  let grouped group = gives_others ~kind:(Group group) (Expr.paths spec) (Fun.const (Group.flow group)) in
  let given () = Scored.given ~wanted:place.wanted ~later:place.later (name, spec) in
  match Stage.change ~vars name spec with
  | Some { how; fate; reads } -> [ { (stage ~kind:(Change (Some how)) reads (Fun.const (Flow.map (Stage.apply how)))) with fate } ]
  | None -> (
    match name with
    | "$match" -> (
      match spec with
      | Document _ -> matching ~vars (conditions spec) :: (if Text_index.is_asked_in spec && given () = [] then [ unscored ] else [])
      | _ -> refuse 15959 "the match filter must be an expression in an object")
    | "$sort" ->
      let fields, sorted = Stage.sort ~vars spec in
      [ stage ~kind:(Sort sorted) (Some fields) (Fun.const (sorted None)) ]
    | "$skip" -> let n = number 5107200 name spec in [ stage ~kind:(Skip n) (Some []) (Fun.const (Flow.skip n)) ]
    | "$limit" ->
      let n = number 5107201 name spec in
      if n = 0 then refuse 15958 "the limit must be positive";
      [ stage ~kind:(Limit n) (Some []) (Fun.const (Flow.limit n)) ]
    | "$sample" ->
      let most, flow = Stage.sample spec and given = given () in
      let kind = match most with Some n when given = [] -> Sample n | _ -> Other in
      [ stage ~kind (Some []) (Fun.const (Scored.by_chance given flow)) ]
    | "$redact" -> [ stage (Expr.paths spec) (Fun.const (Stage.redact ~vars spec)) ]
    | "$unwind" ->
      let ({ at; index; _ } as unwinding : Stage.unwinding), flow = Stage.unwind spec in
      [ stage ~kind:(Unwind unwinding) ~sets:(Option.to_list index) ~changes:[ at ] (Some [ Path.kind_of at ]) (Fun.const flow) ]
    | "$count" -> [ gives_others (Some []) (Fun.const (Stage.count spec)) ]
    | "$group" -> [ grouped (Group.compile ~vars spec) ]
    | "$sortByCount" -> read place "$group" (Group.by_count spec) @ read place "$sort" (Bson.doc [ ("count", Int (-1)) ])
    | "$bucket" ->
      (* a mongod groups by one of two engines, with a number each, and in these it is always the older one *)
      let without = if List.mem "$facet" place.inside || List.mem "$lookup" place.inside then 40066 else 7158303 in
      grouped (Group.bucket ~vars ~without spec) :: read place "$sort" (Bson.doc [ ("_id", Int 1) ])
    | "$bucketAuto" -> [ gives_others (Expr.paths spec) (Fun.const (Group.bucket_auto ~vars spec)) ]
    | "$setWindowFields" ->
      let flow = Window.set_fields ~vars spec in
      [ stage ~kind:(if has_order spec then Ordering else Other) ~sets:(named spec "output")
          (Option.map (List.append (named spec "sortBy")) (Expr.paths spec)) (Fun.const flow) ]
    | "$fill" -> List.concat_map (fun (name, spec) -> read place name spec) (Window.fill ~vars spec)
    | "$densify" ->
      let flow = Densify.densify ~vars spec and paths = named spec "field" @ named spec "partitionByFields" in
      [ stage ~kind:Ordering ~changes:paths (Some paths) (Fun.const flow) ]
    | "$geoNear" -> Nearby.stages ~vars ~wanted:(given ()) ~indexes:place.indexes spec
    | "$score" ->
      let score = Scoring.read ~vars spec in
      (* it says what is wrong with each document, and so no condition goes before it *)
      let fate name : Projection.fate = if name = "" || name == Scored.field then Stays else Changes in
      let kind = if Scoring.is_of_each score then Change None else Other in
      [ { (stage ~kind (Expr.paths (part spec "score")) (Fun.const (Scoring.flow score))) with fate } ]
    | "$rankFusion" | "$scoreFusion" ->
      let compile ~first ~asked =
        let place = { place with later = [ ("$group", asked) ] } in
        fuse (if first then place else { place with vars = { vars with meta = place.known }; inside = "$unionWith" :: place.inside })
      in
      Fusion.stages { vars; from = place.from; compile } name spec
    | "$lookup" ->
      let flow = Join.lookup { vars; compile } spec in
      [ join (Option.map (List.append (named spec "localField")) (Expr.paths (part spec "let"))) flow ]
    | "$graphLookup" ->
      let flow = Join.graph { vars; compile } spec in
      [ join (Expr.paths (part spec "startWith")) flow ]
    | "$unionWith" ->
      let flow = Join.union { vars; compile } spec in
      let behind = match spec with String _ -> [] | _ -> Option.value ~default:[] (Bson.get_list spec "pipeline") in
      let meeting conditions =
        let from = match spec with String _ -> [ ("coll", spec) ] | _ -> List.remove_assoc "pipeline" (Bson.fields spec) in
        List.hd (read place name (Document (from @ [ ("pipeline", Array (behind @ [ Bson.doc [ ("$match", together conditions) ] ])) ])))
      in
      let kind = Union { flow; meeting = (if List.compare_length_with behind Stage.most < 0 then Some meeting else None) } in
      [ stage ~kind (Some []) (flow ~asked:None) ]
    | "$facet" -> [ facet spec (read_facets (compile ~vars ~inside:name) spec) ]
    | "$out" | "$merge" -> ignore (Output.read ~vars name spec); []
    | "$documents" | "$collStats" | "$indexStats" | "$planCacheStats" | "$changeStream" | "$changeStreamSplitLargeEvent" -> []
    | "$currentOp" | "$listSessions" | "$listLocalSessions" | "$queryStats" | "$querySettings" -> refuse 73 "%s is not about a collection" name
    | _ -> refuse 31082 "%s needs a search index, and those are a part of MongoDB Atlas" name)

(* ---- where they may stand -------------------------------------------------------------------------------- *)

and check ~last place (name, spec) =
  match (name, place.inside) with
  | "$match", _ when place.at > 0 && Text_index.is_asked_in spec -> Text_index.not_first ()
  | "$match", "$facet" :: _ when Text_index.is_asked_in spec -> Scored.refuse "textScore"
  | "$match", _ -> Scored.check (if Text_index.is_asked_in spec then Scored.text else []) (Scored.asked spec)
  | ( ("$facet" | "$geoNear" | "$out" | "$merge" | "$documents" | "$collStats" | "$indexStats" | "$planCacheStats" | "$changeStream"
      | "$changeStreamSplitLargeEvent"),
      (nearest :: _ as around) )
    when List.mem "$facet" around ->
    refuse 40600 "%s%s is not allowed to be used within a $facet stage" name (if nearest = "$facet" then "" else " inside of " ^ nearest)
  | "$facet", _ -> Scored.check place.vars.meta (Scored.needed [ (name, spec) ])
  | ("$out" | "$merge" | "$changeStream"), "$unionWith" :: _ -> refuse 31441 "%s is not allowed within a $unionWith's sub-pipeline" name
  | ("$out" | "$merge" | "$changeStream"), _ :: _ -> refuse 51047 "%s is not allowed within a $lookup's sub-pipeline" name
  | ("$out" | "$merge"), _ when place.at < last -> refuse 40601 "%s can only be the final stage in the pipeline" name
  | "$changeStream", _ when place.at > 0 -> refuse 40602 "%s is only valid as the first stage in a pipeline" name
  | "$changeStream", _ -> refuse 40573 "The $changeStream stage is only supported on replica sets"
  | "$changeStreamSplitLargeEvent", _ -> refuse 20 "%s can only be used in a $changeStream pipeline" name
  | ("$documents" | "$collStats" | "$indexStats" | "$planCacheStats"), _ ->
    if place.at > 0 then refuse 40602 "%s is only valid as the first stage in a pipeline." name;
    refuse 73 "%s has no documents of a collection to work on" name
  | _ -> ()

(* As MongoDB does it: first the names of all, then what each is given, and then where they stand. *)
and compile place specs =
  Stage.check_length specs;
  let specs = Fusion.names ~first:(place.first - place.at) specs in
  if List.compare_length_with (List.filter (( <> ) "$facet") place.inside) 20 > 0 then
    refuse 232 "Maximum number of nested sub-pipelines exceeded. Limit is 20";
  let in_facet = match place.inside with inside :: _ -> inside = "$facet" | [] -> false in
  let known, behind = Scored.along ~wanted:place.wanted ~in_facet ~later:place.later place.vars.meta specs in
  let places = List.mapi (fun i (meta, later) -> { place with at = place.at + i; later; vars = { place.vars with meta } }) known in
  let stages = List.concat (List.map2 (fun place (name, spec) -> read place name spec) places specs) in
  List.iter2 (check ~last:(place.at + List.length specs - 1)) places specs;
  let does_something = function { kind = Match { conditions = []; _ } | Skip 0; _ } -> false | _ -> true in
  let stages = arrange ~vars:place.vars (List.filter does_something stages) in
  ((if place.wanted = [] then without_needless_sorts ~vars:place.vars stages else stages), behind)

(* ---- the whole --------------------------------------------------------------------------------------------- *)

(* What the stages are at is in them: the variables that a [$lookup] gives its pipeline, the root for a [$redact], what windows have found. So they are
   for one at a time, and who comes while they are [taken] has them read [anew]. For a part of a pipeline there is no such way: an engine asks for it, and
   reads the whole each time. *)
type t = {
  stages : Pipeline.t;
  output : Output.t option;
  scored : bool;
  leaves : bool;  (** whether something lies beside what comes out *)
  again : bool;  (** whether what is at hand is read more than once *)
  beside : string list;  (** what it asks a collection to say of its documents *)
  asked : string list option;
  taken : bool Atomic.t;
  anew : (unit -> Pipeline.t) option;
}

let compile ?(vars = Vars.none) ?(indexes = []) ?(from = "") ?(view = []) ?(behind = false) ?(wanted = []) specs =
  Limits.check_asked (Array specs);
  let specs = view @ specs in
  let wanted = wanted @ Scored.asked (Array specs) in
  let vars = Expr.at_one_time { vars with meta = Scored.among wanted vars.meta; conditions = false } in
  let known = Scored.of_collection vars.meta in
  let place = { vars; inside = []; from; indexes = Fun.const indexes; wanted; known; later = []; at = Bool.to_int behind; first = List.length view } in
  let read () = compile place specs in
  let stages, known = read () in
  Nearby.check_place ~behind stages;
  let scored = needs_score stages in
  (* whoever has the documents of the first one is told *)
  let told = List.filter (( != ) unscored) in
  let written name = Bson.field name (List.concat_map Bson.fields specs) in
  let output = List.find_map (fun name -> Option.map (Output.read ~vars name) (written name)) [ "$out"; "$merge" ] in
  let again = from = "" && Fusion.is_in specs in
  let anew = Some (fun () -> told (fst (read ()))) in
  { stages = told stages; output; scored; leaves = Scored.is_beside known; again; beside = Scored.are_there place.known; asked = None;
    taken = Atomic.make false; anew }

let with_stages t stages = { t with stages; anew = None }

let part ?asked ?after ~(vars : Vars.t) stages =
  let beside = Scored.(are_there (of_collection vars.meta)) in
  let of_view (view, conditions) = arrange ~vars (view.stages @ (if view.leaves && beside = [] then [ bare ] else []) @ meeting ~vars conditions stages) in
  let stages = Option.fold ~none:stages ~some:of_view after in
  { stages; output = None; scored = needs_score stages; leaves = false; again = false; beside; asked; taken = Atomic.make false; anew = None }

let nobody = nobody
let among = among
let inside = inside
let others = others

let run ?most ?(host = nobody) ?into t docs =
  let host, docs = if t.again then Fusion.at_hand host docs else (host, docs) in
  let through stages =
    let flow = flow (if t.leaves then stages @ [ bare ] else stages) host in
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
let beside t = t.beside

(* Conditions that come from elsewhere can have a text too, and what comes behind that knows what to do with the score. *)
let split ?(host = nobody) ?(conditions = []) t =
  let find, stages = split host ~conditions t.stages in
  (find, { (with_stages t stages) with scored = t.scored || List.exists Text_index.is_asked_in conditions })

let paths t = Option.map (List.filter (( != ) Scored.field)) (paths ?asked:t.asked t.stages)
let fields t = Option.map Path.tops (paths t)
let is_empty t = t.stages = []

let copied t =
  match t.stages with
  | [ { kind = Change (Some (Fields p)); _ } ] when (not t.scored) && (not t.leaves) && t.asked = None && Projection.copies p -> Some p
  | _ -> None

let condition t = match t.stages with [ { kind = Match { asks; _ }; _ } ] when not t.scored -> Some asks | _ -> None

let apart t =
  if t.scored || t.leaves || t.again || t.asked <> None then None
  else Some (List.map (fun stage -> (Bson.Document [ (stage.name, stage.spec) ], with_stages t [ stage ])) t.stages)

let looked_for = Join.wanted
let who_has = Join.who_has

let is_near t = match t.stages with { kind = Near _; _ } :: _ -> true | _ -> false
let is_by_text t = begins_with_text t.stages
let check_measurements ~is_measured t = match t.stages with { kind = Near _; spec; _ } :: _ -> Nearby.check_measurements ~is_measured spec | _ -> ()

(* What lies beside the documents is not where they lie. *)
let grouping t =
  let rec go front = function
    | { kind = Group group; spec; _ } :: rest when not (Scored.is_asked spec) ->
      Option.map (fun grouping -> (List.rev front, grouping, with_stages t rest)) (Grouping.of_group group)
    | { name = "$count"; spec = String name; _ } :: rest -> Some (List.rev front, Grouping.of_count name, with_stages t rest)
    | ({ kind = Match _ | Change (Some _) | Unwind _; _ } as stage) :: rest when not t.scored -> go (stage :: front) rest
    | _ -> None
  in
  if t.beside = [] then go [] t.stages else None

let single t order =
  let sort = match Sorter.fields order with [] -> [ ("$natural", if Sorter.backwards order then -1 else 1) ] | fields -> fields in
  match t.stages with { kind = Group group; _ } :: _ when t.beside = [] -> Grouping.single ~sort group | _ -> None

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

let sampled t = match t.stages with { kind = Sample n; _ } :: rest -> Some (n, with_stages t rest) | _ -> None

(* ---- the parts of a $facet ---- *)

type facets = { parts : (string * t) list; some : bool list -> t; behind : t; steady : bool }

(* A stage in front that says something else each time says it once for all of them. *)
let facets ~vars ~(find : find) t =
  let inner stages = { (with_stages t stages) with leaves = false; asked = None } in
  let rec go front = function
    | { kind = Facet parts; _ } :: rest ->
      let some chosen =
        let those = List.filter_map (fun ((_, stages), it) -> if it then Some stages else None) (List.combine parts chosen) in
        inner (List.rev_append front [ facet everything (List.mapi (fun i stages -> (string_of_int i, stages)) those) ])
      in
      let alone (name, stages) = (name, inner (arrange ~vars (List.rev_append front stages))) in
      Some { parts = List.map alone parts; some; behind = with_stages t rest; steady = Options.is_the_same find.selector }
    | ({ kind = Match _ | Change (Some _); spec; _ } as stage) :: rest when Options.is_the_same spec -> go (stage :: front) rest
    | _ -> None
  in
  let is_one (stage : stage) = match stage.kind with Facet _ -> true | _ -> false in
  if t.scored || t.beside <> [] || not (List.exists is_one t.stages) then None else go [] t.stages

let up_to_facet t =
  let spec = Bson.String "n" in
  let count = { name = "$count"; spec; kind = Other; reads = Some []; fate = Fun.const Projection.Goes; flow = Fun.const (Stage.count spec) } in
  let rec go = function [] | { kind = Facet _; _ } :: _ -> [ count ] | stage :: stages -> stage :: go stages in
  { (with_stages t (go t.stages)) with leaves = false; asked = None }

let start ?(host = nobody) t = started t.stages host

let minds_order ~sorted t =
  let rec go = function
    | { kind = Match _ | Change _ | Join _ | Unwind _; _ } :: rest -> go rest
    | { kind = Sort _ | Ordering; _ } :: _ | { name = "$count"; _ } :: _ -> false
    | { kind = Group group; _ } :: _ -> group_minds_order ~sorted group
    | _ -> true
  in
  go t.stages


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
      | Union { flow; _ } -> Union { flow = (fun ~asked host -> count (flow ~asked host)); meeting = None }
      | Sample _ -> Other
      | kind -> kind
    in
    let written = match stage.kind with Group group -> ("$group", Group.written group) | _ -> (stage.name, stage.spec) in
    ((Bson.Document [ written ], n), { stage with kind; flow = (fun host -> count (stage.flow host)) })
  in
  let counts, stages = List.split (List.map counting t.stages) in
  (counts, with_stages t stages)

let goes_one_by_one t = List.for_all (fun stage -> match stage.kind with Match _ | Change _ | Unwind _ -> true | _ -> stage.name = "$redact") t.stages
