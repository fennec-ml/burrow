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

let%fixture of_json text = Ejson.of_string text
let%fixture score = {|{"$meta": "textScore"}|}

let%fixture refused_of_scores code stages =
  Hunt_unit.check_raises (string_of_int code) (function Refused.Refused (n, _) -> n = code | _ -> false) (fun () -> compile (List.map of_json stages))

let%test_unit "where there is no score" =
  let sort = Printf.sprintf {|{"$sort": {"s": %s}}|} score and text = {|{"$match": {"$text": {"$search": "tea"}}}|} in
  refused_of_scores 40218 [ sort ];
  refused_of_scores 40218 [ Printf.sprintf {|{"$project": {"s": %s}}|} score ];
  refused_of_scores 40218 [ text; Printf.sprintf {|{"$match": {"$expr": {"$gt": [%s, 1]}}}|} score ];
  refused_of_scores 40218 [ text; Printf.sprintf {|{"$lookup": {"from": "b", "as": "l", "pipeline": [%s]}}|} sort ];
  refused_of_scores 40218 [ Printf.sprintf {|{"$facet": {"a": [%s]}}|} text ];
  refused_of_scores 17313 [ {|{"$limit": 1}|}; text ];
  refused_of_scores 17313 [ {|{"$match": {"x": 1}}|}; text ]

let%fixture refused what code f = Hunt_unit.check_raises what (function Refused.Refused (c, _) -> c = code | _ -> false) f
let%fixture one_of_limits () = Bson.int 1

(* a document of so many levels, itself included *)
let%fixture levels n = List.fold_left (fun d _ -> Bson.doc [ ("a", d) ]) (Bson.doc [ ("x", one_of_limits ()) ]) (List.init (n - 1) Fun.id)

(* what takes so many of something, and what it says to one more *)
let%fixture up_to most code what f =
  ignore (f most);
  refused (Printf.sprintf "%s: %d" what (most + 1)) code (fun () -> f (most + 1))

let%test_unit "the levels of what is asked" =
  let around n v = List.fold_left (fun v _ -> Bson.doc [ ("$nor", Bson.array [ v ]) ]) v (List.init n Fun.id) in
  up_to 99 15 "selector" (fun n -> Matcher.compile (around n (levels 1)));
  up_to 200 15 "projection" (fun n -> Projection.compile (levels n));
  up_to 197 15 "pipeline" (fun n -> compile [ Bson.doc [ ("$match", Bson.doc [ ("a", levels n) ]) ] ])

let%test_unit "the pipelines of a pipeline" =
  let within n = List.fold_left (fun l _ -> [ Bson.doc [ ("$unionWith", Bson.doc [ ("coll", Bson.str "c"); ("pipeline", Bson.array l) ]) ] ]) [] (List.init n Fun.id) in
  up_to 20 232 "one in the other" (fun n -> compile (within n));
  let stages n = List.init n (fun _ -> Bson.doc [ ("$set", Bson.doc [ ("a", one_of_limits ()) ]) ]) in
  up_to 1000 7749501 "stages" (fun n -> compile (stages n));
  up_to 1000 7749501 "stages of a $facet" (fun n -> compile [ Bson.doc [ ("$facet", Bson.doc [ ("f", Bson.array (stages n)) ]) ] ]);
  up_to 1000 7749501 "of an update" (fun n -> Modifier.compile (Bson.array (stages n)))

(* Of so many parts each takes a moment only, and all of them together much longer than anyone is to wait. *)
let%fixture n = 10_000

let%fixture name k = Printf.sprintf "f%d" k

(* a few and many, on both sides of where a table is made *)
let%fixture sizes = [ 1; 15; 16; 17; 40; 600 ]

let%fixture each f = List.iter (fun n -> f n (Printf.sprintf " (%d)" n)) sizes

let%test_unit "the outputs of a window" =
  let refused paths =
    let output = Bson.doc (List.map (fun path -> (path, Bson.doc [ ("$sum", Bson.int 1) ])) paths) in
    match compile [ Bson.doc [ ("$setWindowFields", Bson.doc [ ("output", output) ]) ] ] with _ -> false | exception Refused.Refused (6307900, _) -> true
  in
  each (fun n what ->
      let paths = List.init n (fun k -> name k ^ ".a") in
      Hunt_unit.check ("beside each other" ^ what) (not (refused (paths @ [ "f0.b"; "f0.ab"; "f" ])));
      List.iter (fun one -> Hunt_unit.check (one ^ what) (refused (paths @ [ one ]) && refused (one :: paths))) [ "f0"; "f0.a.b"; "f0.a" ])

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

let%fixture l docs = Bson.Array docs
let%fixture run_of_fusions ?host stages docs = run ?host (compile stages) (List.to_seq docs)
let%fixture below state n = Random.State.int state n
let%fixture one state l = List.nth l (below state (List.length l))
let%fixture maybe state part = Random.State.float state 1. < part
let%fixture some state part stage = if maybe state part then [ stage () ] else []
let%fixture meta name = Bson.doc [ ("$meta", Bson.str name) ]

let%fixture docs state =
  let value most = if maybe state 0.5 then Bson.int (below state most - 2) else Bson.Float (float_of_int (below state (2 * most)) /. 2.) in
  let field name most = if maybe state 0.15 then [] else [ (name, value most) ] in
  List.init (below state 40) (fun n -> Bson.doc ((("_id", Bson.int n) :: field "a" 6) @ field "b" 30))

let%fixture selecting state = Bson.doc [ ("$match", Bson.doc [ ("b", Bson.doc [ ("$gt", Bson.int (below state 15)) ]) ]) ]
let%fixture limiting state () = Bson.doc [ ("$limit", Bson.int (1 + below state 20)) ]

(* ---- added up here ------------------------------------------------------------------------------------------ *)
let%fixture number_of_fusions v = Option.value ~default:0. (Option.bind v Bson.as_float)

(* What each document that one of the pipelines finds is worth there. *)
let%fixture places field docs =
  let place (found, before, rank) (n, doc) =
    let key = Option.value ~default:Bson.Null (Bson.get doc field) in
    let rank = if Option.fold ~none:false ~some:(fun before -> Bson.compare before key = 0) before then rank else n + 1 in
    ((Bson.field "_id" (Bson.fields doc) |> Option.get, 1. /. float_of_int (60 + rank)) :: found, Some key, rank)
  in
  let found, _, _ = List.fold_left place ([], None, 0) (List.mapi (fun n doc -> (n, doc)) docs) in
  found

(* The best first, and those with the same by their _id. *)
let%fixture together_of_fusions parts =
  let worth id part = List.fold_left (fun best (other, v) -> if other = id then Float.max best v else best) 0. part in
  let ids = List.sort_uniq Bson.compare (List.concat_map (List.map fst) parts) in
  let all = List.map (fun id -> (id, List.fold_left (fun sum part -> sum +. worth id part) 0. parts)) ids in
  List.stable_sort (fun (_, a) (_, b) -> Float.compare b a) (List.map (fun (id, v) -> (id, Float.round (v *. 1e9))) all)

let%fixture agree what expected got =
  let show l = String.concat " " (List.map (fun (id, v) -> Printf.sprintf "%s:%.0f" (Bson.to_string id) v) l) in
  let got = List.map (fun doc -> (Option.get (Bson.get doc "_id"), Float.round (number_of_fusions (Bson.get doc "s") *. 1e9))) got in
  (* those that are the same but for the last bits come in any order *)
  let by_id = List.sort (fun (a, _) (b, _) -> Bson.compare a b) in
  Hunt_unit.check_eq what ~show ~expected:(by_id expected) ~got:(by_id got);
  Hunt_unit.check (what ^ ", the best first") (List.map snd expected = List.map snd got)

let%fixture see () = Bson.doc [ ("$project", Bson.doc [ ("s", meta "score") ]) ]
let%fixture names state = List.filteri (fun n _ -> n <= below state 4) [ "a"; "Z"; "b"; "_c" ]
let%fixture in_order parts = List.map snd (List.sort (fun (a, _) (b, _) -> String.compare a b) parts)
let%fixture weights state names = List.map (fun name -> (name, one state [ 1.; 2.; 0.5; 0. ])) names

let%prop "$rankFusion adds up the places" = fun (seed : int) ->
  let state = Random.State.make [| seed |] in
  let docs = docs state and names = names state in
  let weights = weights state names in
  let pipeline name =
    let field = one state [ "a"; "b"; "_id" ] in
    let sort () = Bson.doc [ ("$sort", Bson.doc [ (field, Bson.int (one state [ 1; -1 ])) ]) ] in
    (name, field, some state 0.5 (fun () -> selecting state) @ [ sort () ] @ some state 0.6 (limiting state))
  in
  let pipelines = List.map pipeline names in
  let part (name, field, stages) = (name, List.map (fun (id, v) -> (id, v *. List.assoc name weights)) (places field (run_of_fusions stages docs))) in
  let input = Bson.doc [ ("pipelines", Bson.doc (List.map (fun (name, _, stages) -> (name, l stages)) pipelines)) ] in
  let combination = Bson.doc [ ("weights", Bson.doc (List.map (fun (name, w) -> (name, Bson.Float w)) weights)) ] in
  let got = run_of_fusions [ Bson.doc [ ("$rankFusion", Bson.doc [ ("input", input); ("combination", combination) ]) ]; see () ] docs in
  agree "ranks" (together_of_fusions (in_order (List.map part pipelines))) got;
  true

let%fixture scaled values =
  let least = List.fold_left Float.min infinity values and most = List.fold_left Float.max neg_infinity values in
  fun v -> if least = most then 0. else (v -. least) /. (most -. least)

let%fixture normal how weight found =
  let weighed (id, v) = (id, v *. weight) in
  match how with
  | "sigmoid" -> List.map (fun (id, v) -> weighed (id, 1. /. (1. +. exp (-.v)))) found
  | "minMaxScaler" -> let found = List.map weighed found in let scale = scaled (List.map snd found) in List.map (fun (id, v) -> (id, scale v)) found
  | _ -> List.map weighed found

let%prop "$scoreFusion adds up the scores" = fun (seed : int) ->
  let state = Random.State.make [| seed |] in
  let docs = docs state and names = names state and how = one state [ "none"; "sigmoid"; "minMaxScaler" ] in
  let weights = weights state names in
  let score () =
    let e = Bson.doc [ ("$ifNull", l [ Bson.str (one state [ "$a"; "$b"; "$_id" ]); Bson.int 0 ]) ] in
    Bson.doc [ ("$score", Bson.doc [ ("score", e); ("normalization", Bson.str (one state [ "none"; "sigmoid"; "minMaxScaler" ])); ("weight", Float (one state [ 1.; 0.5 ])) ]) ]
  in
  let best_first = Bson.doc [ ("$sort", Bson.doc [ ("s", meta "score"); ("_id", Bson.int 1) ]) ] in
  let pipeline name = (name, some state 0.5 (fun () -> selecting state) @ [ score () ] @ if maybe state 0.5 then best_first :: [ limiting state () ] else []) in
  let pipelines = List.map pipeline names in
  let part (name, stages) =
    let found = List.map (fun doc -> (Option.get (Bson.get doc "_id"), number_of_fusions (Bson.get doc "s"))) (run_of_fusions (stages @ [ see () ]) docs) in
    (name, normal how (List.assoc name weights) found)
  in
  let input = Bson.doc [ ("pipelines", Bson.doc (List.map (fun (name, stages) -> (name, l stages)) pipelines)); ("normalization", Bson.str how) ] in
  let combination = Bson.doc [ ("weights", Bson.doc (List.map (fun (name, w) -> (name, Bson.Float w)) weights)) ] in
  let got = run_of_fusions [ Bson.doc [ ("$scoreFusion", Bson.doc [ ("input", input); ("combination", combination) ]) ]; see () ] docs in
  let many = float_of_int (List.length names) in
  let average = List.map (fun (id, v) -> (id, v /. many)) in
  agree ("scores, " ^ how) (together_of_fusions (List.map average (in_order (List.map part pipelines)))) got;
  true

(* ---- beside a document ---------------------------------------------------------------------------------------- *)
let%fixture rec is_clean : Bson.t -> bool = function
  | Document fields -> List.for_all (fun (name, v) -> name <> Scored.field && is_clean v) fields
  | Array l -> List.for_all is_clean l
  | _ -> true

(* Stages of all kinds, some of which give a score and some of which ask for one. *)
let%fixture rec stages state depth =
  let score () = Bson.doc [ ("$score", Bson.doc [ ("score", Bson.doc [ ("$ifNull", l [ Bson.str "$a"; Bson.int 1 ]) ]); ("scoreDetails", Bool (maybe state 0.5)) ]) ] in
  let fusion () =
    let by field up = Bson.doc [ ("$sort", Bson.doc [ (field, Bson.int up) ]) ] in
    let pipelines = Bson.doc [ ("x", l [ by "a" 1 ]); ("y", l [ by "b" (-1); Bson.doc [ ("$limit", Bson.int 5) ] ]) ] in
    Bson.doc [ ("$rankFusion", Bson.doc [ ("input", Bson.doc [ ("pipelines", pipelines) ]) ]) ]
  in
  let within () = l (stages state (depth + 1)) in
  let ask () = Bson.doc [ ("$set", Bson.doc [ ("m", meta "score") ]) ] in
  let stage () =
    match below state (if depth > 1 then 12 else 16) with
    | 0 -> score ()
    | 1 -> ask ()
    | 2 -> Bson.doc [ ("$replaceWith", Bson.doc [ ("_id", Bson.str "$_id"); ("a", Bson.str "$a"); ("r", Bson.str "$$ROOT") ]) ]
    | 3 -> Bson.doc [ ("$group", Bson.doc [ ("_id", Bson.str "$a"); ("all", Bson.doc [ ("$push", Bson.str "$$ROOT") ]); ("best", Bson.doc [ ("$max", Bson.str "$$CURRENT") ]) ]) ]
    | 4 -> Bson.doc [ ("$redact", Bson.str "$$KEEP") ]
    | 5 -> Bson.doc [ ("$sort", Bson.doc [ ("s", meta "score"); ("a", Bson.int 1) ]) ]
    | 6 -> Bson.doc [ ("$limit", Bson.int (1 + below state 9)) ]
    | 7 -> Bson.doc [ ("$setWindowFields", Bson.doc [ ("sortBy", Bson.doc [ ("a", Bson.int 1) ]); ("output", Bson.doc [ ("w", Bson.doc [ ("$push", Bson.str "$$ROOT") ]) ]) ]) ]
    | 8 -> Bson.doc [ ("$project", Bson.doc [ ("a", Bson.int 1); ("f", Bson.doc [ ("$objectToArray", Bson.str "$$ROOT") ]) ]) ]
    | 9 -> selecting state
    | 10 -> Bson.doc [ ("$bucketAuto", Bson.doc [ ("groupBy", Bson.str "$a"); ("buckets", Bson.int 3); ("output", Bson.doc [ ("all", Bson.doc [ ("$push", Bson.str "$$ROOT") ]) ]) ]) ]
    | 11 -> Bson.doc [ ("$match", Bson.doc [ ("$expr", Bson.doc [ ("$ne", l [ Bson.str "$$ROOT"; Bson.int 5 ]) ]) ]) ]
    | 12 -> Bson.doc [ ("$facet", Bson.doc [ ("x", within ()); ("y", within ()) ]) ]
    | 13 -> Bson.doc [ ("$unionWith", Bson.doc [ ("coll", Bson.str "others"); ("pipeline", within ()) ]) ]
    | 14 -> Bson.doc [ ("$lookup", Bson.doc [ ("from", Bson.str "others"); ("as", Bson.str "j"); ("let", Bson.doc [ ("r", Bson.str "$$ROOT") ]); ("pipeline", within ()) ]) ]
    | _ -> Bson.doc [ ("$graphLookup", Bson.doc [ ("from", Bson.str "others"); ("as", Bson.str "g"); ("startWith", Bson.str "$a"); ("connectFromField", Bson.str "a"); ("connectToField", Bson.str "b") ]) ]
  in
  some state 0.3 (fun () -> if maybe state 0.5 then score () else fusion ()) @ List.init (below state 5) (fun _ -> stage ())

let%test_unit "nobody sees what lies beside a document [budget 800ms: 4,000 pipelines by chance]" =
  let ran = ref 0 in
  for seed = 1 to 4000 do
    let state = Random.State.make [| seed |] in
    let docs = docs state and host = among (fun _ -> List.to_seq (docs state)) and stages = stages state 0 in
    match run_of_fusions ~host stages docs with
    | exception Refused.Refused _ -> ()
    | found ->
      incr ran;
      if not (List.for_all is_clean found) then Hunt_unit.check (Bson.to_string (l stages)) false
  done;
  Hunt_unit.check (Printf.sprintf "%d ran" !ran) (!ran > 1000)

(* How often others are asked for by documents with these values, if an index leads to them and each question finds one of so many bytes. *)
let%fixture asked ?(bytes = 10) ?(value = Bson.int) values =
  let times = ref 0 in
  let answer ~vars:_ _ ?asked:_ _ _ (out : Output.writing) =
    incr times;
    ignore (out.push (Bson.doc [ ("text", Bson.str (String.make bytes 'x')) ]));
    out.finish ()
  in
  let by_k = Key.of_description (Bson.doc [ ("key", Bson.doc [ ("k", Bson.int 1) ]); ("name", Bson.str "k_1") ]) in
  let join = Bson.doc [ ("$lookup", Bson.doc [ ("from", Bson.str "others"); ("localField", Bson.str "k"); ("foreignField", Bson.str "k"); ("as", Bson.str "found") ]) ] in
  let host = { nobody with run = answer; indexes = (fun _ -> [ by_k ]) } in
  let is_right doc = Bson.get_list doc "found" = Some [ Bson.doc [ ("text", Bson.str (String.make bytes 'x')) ] ] in
  let into : Output.writing = { push = (fun doc -> Hunt_unit.check "found" (is_right doc); true); finish = ignore } in
  ignore (run ~host ~into (compile [ join ]) (Seq.map (fun n -> Bson.doc [ ("k", value n) ]) values));
  !times

let%fixture turns n ~of_ = Seq.init n (fun k -> k mod of_)
let%fixture is what expected got = Hunt_unit.check_eq what ~show:string_of_int ~expected ~got

let%test_unit "each value once" =
  is "a few" 10 (asked (turns 1000 ~of_:10));
  is "each its own" 1000 (asked (turns 1000 ~of_:1000))

let%test_unit "many values find room in the end" =
  let times = asked (turns 50_000 ~of_:5000) in
  Hunt_unit.check (Printf.sprintf "%d times, not much more than the first time for each" times) (times < 25_000)

let%test_unit "what is long is not kept [budget 400ms: texts of up to 16 MB]" =
  is "short enough" 3 (asked ~bytes:100_000 (turns 30 ~of_:3));
  is "too long" 30 (asked ~bytes:200_000 (turns 30 ~of_:3));
  let long bytes n = Bson.str (String.make bytes 'x' ^ string_of_int n) in
  is "asked by what is short enough" 3 (asked ~value:(long 100_000) (turns 30 ~of_:3));
  is "asked by what is too long" 30 (asked ~value:(long 200_000) (turns 30 ~of_:3));
  is "or longer than any document" 2 (asked ~value:(Fun.const (Bson.Array [ Bson.int 1; long (Codec.most_bytes + 1) 0; Bson.int 2 ])) (turns 2 ~of_:1))

(* The same text for all of them, which is counted for each. *)
let%fixture of_a_megabyte () = Bson.str (String.make 1_000_000 'x')

(* How often others are asked for by so many documents, if there are two of them for each [k]. What is found has to be right in any case. *)
let%fixture times ?(ours = Bson.Null) ~text many stage found =
  let others = List.init (2 * many) (fun n -> Bson.doc [ ("_id", Bson.int n); ("k", Bson.int (n / 2)); ("text", text) ]) and times = ref 0 in
  let host = among (fun _ () -> incr times; List.to_seq others ()) in
  let docs = List.init many (fun k -> Bson.doc [ ("k", Bson.int k); ("ours", ours) ]) in
  let made = run ~host (compile [ stage ]) (List.to_seq docs) in
  let is_right k doc = Bson.get_list doc "found" = Some (List.filter (found k) others) in
  Hunt_unit.check "each has its own" (List.length made = many && List.for_all Fun.id (List.mapi is_right made));
  !times

let%test_unit "not too much is held at once" =
  let small = Bson.str "x" and large = (of_a_megabyte ()) in
  let of_k k other = Bson.get_int other "k" = Some k in
  let lookup = Bson.doc [ ("$lookup", Bson.doc [ ("from", Bson.str "others"); ("localField", Bson.str "k"); ("foreignField", Bson.str "k"); ("as", Bson.str "found") ]) ] in
  (* two megabytes for each: 128 of them are asked for again in halves until it is no more than 100 MB, and those after them are fewer from the beginning *)
  let is_in_parts what n = Hunt_unit.check (Printf.sprintf "%s: %d times" what n) (n >= 7 && n <= 14) in
  is "found for many" 2 (times ~text:small 200 lookup of_k);
  is_in_parts "for some of them" (times ~text:large 200 lookup of_k);
  let from_there = [ ("startWith", Bson.str "$k"); ("connectFromField", Bson.str "none"); ("connectToField", Bson.str "k") ] in
  let graph = Bson.doc [ ("$graphLookup", Bson.doc (("from", Bson.str "others") :: ("as", Bson.str "found") :: from_there)) ] in
  is "reached by many" 2 (times ~text:small 200 graph of_k);
  is_in_parts "by some of them" (times ~text:large 200 graph of_k);
  let either = Bson.doc [ ("$or", Bson.Array [ Bson.doc [ ("$lt", Bson.Array [ Bson.str "$k"; Bson.int 2 ]) ]; Bson.doc [ ("$eq", Bson.Array [ Bson.str "$k"; Bson.str "$$k" ]) ] ]) ] in
  let pipeline = Bson.Array [ Bson.doc [ ("$match", Bson.doc [ ("$expr", either) ]) ] ] in
  let once = Bson.doc [ ("$lookup", Bson.doc [ ("from", Bson.str "others"); ("let", Bson.doc [ ("k", Bson.str "$k") ]); ("pipeline", pipeline); ("as", Bson.str "found") ]) ] in
  let first_or k other = of_k k other || Option.get (Bson.get_int other "k") < 2 in
  is "kept for all" 1 (times ~text:small 60 once first_or);
  is "asked for by each" 61 (times ~text:large 60 once first_or);
  is "large ones that look for others" 10 (times ~ours:(Bson.str (String.make 10_000_000 'x')) ~text:small 100 lookup of_k)

(* Pipelines that have to remember of each document what they are at. *)
let%fixture remembering =
  [ ("$lookup", {|{"$lookup": {"from": "others", "let": {"n": "$n"}, "pipeline": [{"$match": {"$expr": {"$lt": ["$n", {"$add": ["$$n", {"$size": {"$range": [0, 2]}}]}]}}}], "as": "l"}}|});
    ("$redact", {|{"$redact": {"$cond": [{"$and": [{"$gt": [{"$size": {"$range": [0, 3]}}, 1]}, {"$lt": ["$$ROOT.n", 5]}]}, "$$DESCEND", "$$PRUNE"]}}|});
    ("$setWindowFields", {|{"$setWindowFields": {"sortBy": {"n": 1}, "output": {"a": {"$sum": "$n"}, "b": {"$push": "$n", "window": {"documents": [-1, 0]}}}}}|}) ]

let%fixture numbered from = List.init 4 (fun k -> Bson.doc [ ("n", Bson.int (from + k)); ("in", Bson.doc [ ("n", Bson.int 0) ]) ])

let%test_unit "a pipeline that several run at the same time [budget 300ms: 4 domains, 2,000 times each]" =
  let others = among (fun _ -> List.to_seq (numbered 0)) and turns = !Pace.turns in
  let run pipeline from = run ~host:others pipeline (List.to_seq (numbered from)) in
  let is_right (what, stage) =
    let compile () = compile [ Ejson.of_string stage ] in
    let low = run (compile ()) 0 and high = run (compile ()) 9 and shared = compile () in
    (* as fibers do it: whenever one makes room, another one runs it for other documents *)
    let rec another () =
      Pace.make_room := ignore;
      Hunt_unit.check (what ^ ", in the middle of another run") (run shared 9 = high);
      Pace.make_room := another
    in
    Pace.turns := 1;
    Pace.make_room := another;
    let got = Fun.protect (fun () -> run shared 0) ~finally:(fun () -> Pace.turns := turns; Pace.make_room := ignore) in
    Hunt_unit.check (what ^ ", with other runs in between") (got = low);
    let domain k =
      let from, expected = if k land 1 = 0 then (0, low) else (9, high) in
      Domain.spawn (fun () -> List.for_all (fun _ -> run shared from = expected) (List.init 2000 Fun.id))
    in
    Hunt_unit.check (what ^ ", in several domains") (List.for_all Domain.join (List.init 4 domain))
  in
  List.iter is_right remembering

(* ---- by chance --------------------------------------------------------------------------------------------- *)
let%fixture pick l = List.nth l (Random.int (List.length l))

let%fixture rec value depth : Bson.t =
  match Random.int (if depth = 0 then 5 else 10) with
  | 0 -> Null
  | 1 -> Int 1
  | 2 -> Int (Random.int 4)
  | 3 -> Bson.str "x"
  | 4 -> Float 1.
  | 5 | 6 -> Array (List.init (Random.int 4) (fun _ -> value (depth - 1)))
  | _ -> Document (List.filter_map (fun name -> if Random.int 3 = 0 then None else Some (name, value (depth - 1))) [ "t"; "q"; "0"; "r"; "l" ])

let%fixture document k = Bson.doc ([ ("_id", Bson.Int k); ("a", value 1) ] @ if Random.int 9 = 0 then [] else [ ("o", value 3) ])
let%fixture path () = pick [ "o"; "o.t"; "o.t"; "o.t.q"; "o.q"; "o.q.r"; "o.q.t"; "o.0"; "o.0.t"; "o.t.0"; "o.l"; "o.l.t"; "a"; "a.t"; "_id" ]

let%fixture stage () =
  let changed () = pick [ "o.q"; "o.q"; "o.q.r"; "o.0"; "o.t"; "o"; "a.q" ] in
  match Random.int 11 with
  | 0 | 1 -> Bson.doc [ ("$set", Bson.doc [ (changed (), pick [ Bson.str "$a"; Int 1; Bson.str "$o.t"; Bson.doc [ ("$type", Bson.str "$o") ] ]) ]) ]
  | 2 -> Bson.doc [ ("$unset", Bson.str (changed ())) ]
  | 3 -> Bson.doc [ ("$project", Bson.doc [ (changed (), Bson.Int 0) ]) ]
  | 4 -> Bson.doc [ ("$project", Bson.doc [ ("o.t", Bson.Int 1); ("o.q", pick [ Bson.str "$a"; Int 1 ]) ]) ]
  | 5 -> Bson.doc [ ("$project", Bson.doc [ (changed (), Bson.Int 1) ]) ]
  | 6 -> Bson.doc [ ("$unwind", Bson.str (pick [ "$o.l"; "$o"; "$o.q.l"; "$a" ])) ]
  | 7 ->
    let index = if Random.bool () then [ ("includeArrayIndex", Bson.str (pick [ "o.n"; "n"; "a.n" ])) ] else [] in
    Bson.doc [ ("$unwind", Bson.doc ([ ("path", Bson.str (pick [ "$o.l"; "$o.t"; "$a" ])); ("preserveNullAndEmptyArrays", Bson.bool true) ] @ index)) ]
  | 8 -> Bson.doc [ ("$unionWith", pick [ Bson.str "others"; Bson.doc [ ("coll", Bson.str "others"); ("pipeline", Bson.array [ Bson.doc [ ("$limit", Bson.Int 2) ] ]) ] ]) ]
  | 9 ->
    let asked = Bson.doc [ ("$eq", Bson.array [ Bson.str (pick [ "$t"; "$q"; "$0"; "$r" ]); pick [ Bson.Int 1; Bson.str "x"; Null ] ]) ] in
    Bson.doc [ ("$redact", Bson.doc [ ("$cond", Bson.array [ asked; Bson.str "$$PRUNE"; Bson.str (pick [ "$$DESCEND"; "$$DESCEND"; "$$KEEP" ]) ]) ]) ]
  | _ ->
    let at = pick [ "o.t"; "o.l"; "a" ] in
    Bson.doc [ ("$lookup", Bson.doc [ ("from", Bson.str "others"); ("localField", Bson.str at); ("foreignField", Bson.str "k"); ("as", Bson.str (pick [ "o.q"; "a"; "o" ])) ]) ]

let%test_unit "the first and the last ones of a group, in any order, and whoever is as good as another [budget 300ms: 3,000 pipelines by chance]" =
  Random.init 6;
  let keys = [ "a"; "o"; "o.t"; "o.q"; "_id"; "k" ] in
  for _ = 1 to 3000 do
    let docs = List.init 14 (fun k -> Bson.Document (Bson.fields (document k) @ [ ("k", value 0) ])) in
    let by = List.sort_uniq compare (List.init (1 + Random.int 2) (fun _ -> pick keys)) in
    let sort = Bson.doc [ ("$sort", Bson.doc (List.map (fun key -> (key, Bson.Int (pick [ 1; -1 ]))) by)) ] in
    let input () = pick [ Bson.str "$_id"; Bson.str "$_id"; Bson.str "$o.t"; Bson.str "$$ROOT"; Bson.doc [ ("i", Bson.str "$_id"); ("m", Bson.str "$missing") ] ] in
    let fold i =
      let one = pick [ "$first"; "$last"; "$firstN"; "$lastN"; "$max" ] in
      (Printf.sprintf "f%d" i, Bson.doc [ (one, if String.ends_with ~suffix:"N" one then Bson.doc [ ("input", input ()); ("n", Bson.Int (1 + Random.int 3)) ] else input ()) ])
    in
    let stages = [ sort; Bson.doc [ ("$group", Bson.doc (("_id", pick [ Bson.str "$k"; Bson.str "$o.t"; Null ]) :: List.init (1 + Random.int 2) fold)) ] ] in
    let run stages docs = run (compile stages) (List.to_seq docs) in
    match List.fold_left (fun docs stage -> run [ stage ] docs) docs stages with
    | exception Refused.Refused _ -> ()
    | expected ->
      let sorted docs = List.sort compare (List.map Key_codec.encode docs) in
      Hunt_unit.check_eq (String.concat ", " (List.map Bson.to_string stages) ^ " of " ^ String.concat "\n" (List.map Bson.to_string docs))
        ~show:(fun docs -> String.concat "\n" (List.map Bson.to_string docs)) ~equal:(fun a b -> sorted a = sorted b) ~expected ~got:(run stages docs)
  done

(* ends after so many questions, for none of these would ever end *)
let%fixture asked_within most f =
  let n = ref 0 in
  Pace.make_room := (fun () -> incr n; if !n > most then raise Exit);
  Fun.protect f ~finally:(fun () -> Pace.make_room := ignore)

let%fixture ends what f = Hunt_unit.check_raises what (fun e -> e = Exit) (fun () -> asked_within 100 f)
let%fixture rec doubled_document n = if n = 0 then Bson.doc [ ("a", Bson.int 1) ] else let v = doubled_document (n - 1) in Bson.doc [ ("a", Bson.array [ v; v ]) ]
let%fixture path_of_pace n = String.concat "." (List.init n (fun _ -> "a"))

let%test_unit "paths through documents that are in others twice" =
  let doc = doubled_document 60 in
  let stage s = List.length (run (compile [ Bson.doc s ]) (List.to_seq [ doc ])) in
  ends "an expression" (fun () -> stage [ ("$project", Bson.doc [ ("v", Bson.str ("$" ^ path_of_pace 61)) ]) ]);
  ends "a selector" (fun () -> stage [ ("$match", Bson.doc [ (path_of_pace 61, Bson.int 5) ]) ]);
  ends "a projection" (fun () -> stage [ ("$project", Bson.doc [ (path_of_pace 61, Bson.int 1) ]) ]);
  ends "$redact" (fun () -> stage [ ("$redact", Bson.str "$$DESCEND") ]);
  ends "an order" (fun () -> stage [ ("$sort", Bson.doc [ (path_of_pace 61, Bson.int 1) ]) ]);
  let rec schema n = if n = 0 then Bson.doc [] else Bson.doc [ ("properties", Bson.doc [ ("a", Bson.doc [ ("items", schema (n - 1)) ]) ]) ] in
  ends "a schema" (fun () -> stage [ ("$match", Bson.doc [ ("$jsonSchema", schema 60) ]) ])

let%test_unit "what has very many parts [budget 700ms: so many that a recursion would end the stack]" =
  let asks ?(least = n / 256) what f =
    let asked = ref 0 in
    Pace.make_room := (fun () -> incr asked);
    Fun.protect f ~finally:(fun () -> Pace.make_room := ignore);
    Hunt_unit.check (Printf.sprintf "%s asks %d times" what !asked) (!asked >= least)
  in
  let name k = Printf.sprintf "f%d" k in
  let each f = List.init n f and fields f = Bson.doc (List.init n (fun k -> (name k, f k))) in
  let doc = Bson.doc [ ("o", fields Bson.int); ("l", Bson.array (each Bson.int)); ("docs", Bson.array (each (fun k -> Bson.doc [ ("a", Bson.int k) ]))) ] in
  let bytes = Codec.encode doc in
  asks "writing" (fun () -> ignore (Codec.encode doc));
  asks "measuring" (fun () -> ignore (Codec.length doc));
  asks "reading" ~least:(String.length bytes / 40_000) (fun () -> ignore (Codec.decode bytes));
  let expression what e = asks what (fun () -> ignore (Expr.run (Expr.compile e) doc)) in
  let paths = each (fun _ -> Bson.str "$o.f1") in
  List.iter (fun op -> expression op (Bson.doc [ (op, Bson.array paths) ])) [ "$sum"; "$add"; "$max"; "$and" ];
  List.iter (fun op -> expression op (Bson.doc [ (op, Bson.array (each (fun _ -> Bson.str "$none"))) ])) [ "$ifNull"; "$or"; "$concatArrays" ];
  expression "an array of paths" (Bson.array paths);
  expression "$in" (Bson.doc [ ("$in", Bson.array [ Bson.str "$o"; Bson.doc [ ("$literal", Bson.array (each Bson.int)) ] ]) ]);
  expression "$zip" (Bson.doc [ ("$zip", Bson.doc [ ("inputs", Bson.array (each (fun _ -> Bson.array [ Bson.str "$o.f1" ]))) ]) ]);
  expression "$switch" (Bson.doc [ ("$switch", Bson.doc [ ("branches", Bson.array (each (fun k -> Bson.doc [ ("case", Bson.str "$none"); ("then", Bson.int k) ]))); ("default", Bson.int 0) ]) ]);
  expression "$sortArray" (Bson.doc [ ("$sortArray", Bson.doc [ ("input", Bson.array [ Bson.doc []; Bson.doc [] ]); ("sortBy", fields (fun _ -> Bson.int 1)) ]) ]);
  expression "$regexFindAll" (Bson.doc [ ("$regexFindAll", Bson.doc [ ("input", Bson.str (String.make n 'a')); ("regex", Bson.str "a") ]) ]);
  let update what u = asks what (fun () -> ignore (Modifier.apply (Modifier.compile (Bson.doc u)) doc)) in
  update "$rename" [ ("$rename", Bson.doc (List.init n (fun k -> ("o." ^ name k, Bson.str ("p." ^ name k))))) ];
  update "$set in documents of an array" [ ("$set", Bson.doc [ ("docs.$[].a", Bson.int 0) ]) ];
  let selector what q = asks what (fun () -> ignore (Matcher.matches (Matcher.compile (Bson.doc q)) doc)) in
  selector "patterns, at an array" [ ("l", Bson.doc [ ("$in", Bson.array [ Regex { pattern = "a"; options = "" } ]) ]) ];
  let schema what of_ = selector what [ ("$jsonSchema", Bson.doc [ ("properties", Bson.doc [ of_ ]) ]) ] in
  schema "items of a schema" ("l", Bson.doc [ ("items", Bson.doc [ ("bsonType", Bson.str "int") ]) ]);
  schema "no two items alike" ("l", Bson.doc [ ("uniqueItems", Bson.bool true) ]);
  schema "patterns of a schema" ("o", Bson.doc [ ("patternProperties", Bson.doc [ ("^g", Bson.doc []) ]) ]);
  let window = [ ("sortBy", Bson.doc [ ("a", Bson.int 1) ]); ("output", fields (fun _ -> Bson.doc [ ("$sum", Bson.int 1) ])) ] in
  asks "the outputs of a window" (fun () -> ignore (compile [ Bson.doc [ ("$setWindowFields", Bson.doc window) ] ]));
  let sums = compile [ Bson.doc [ ("$group", Bson.doc (("_id", Bson.Null) :: List.init n (fun k -> (name k, Bson.doc [ ("$sum", Bson.str ("$o." ^ name k)) ])))) ] ] in
  asks "a document for the outputs of a group" (fun () -> ignore (List.length (run sums (Seq.return doc))))

let output t = t.output
let scored t = t.scored
let beside t = t.beside

(* Conditions that come from elsewhere can have a text too, and what comes behind that knows what to do with the score. *)
let split ?(host = nobody) ?(conditions = []) t =
  let find, stages = split host ~conditions t.stages in
  (find, { (with_stages t stages) with scored = t.scored || List.exists Text_index.is_asked_in conditions })

(* what [$text] has found: a document with an [_id] of 1 has a score of 1.5, and so on *)
let%fixture found () = List.map (fun n -> Scored.put (Some (float_of_int n +. 0.5)) (of_json (Printf.sprintf {|{"_id": %d, "x": %d}|} n (n mod 2)))) [ 1; 2; 3 ]

let%fixture gives what stages expected =
  let find, rest = split (compile (List.map of_json ({|{"$match": {"$text": {"$search": "tea"}}}|} :: stages))) in
  let found = if scored rest then (found ()) else List.map Scored.bare (found ()) in
  let sorted = Sorter.sort (Sorter.compile ~vars:{ Vars.none with meta = Scored.text } find.sort) found in
  let got = Bson.Array (run rest (Seq.take (Option.value ~default:max_int find.limit) (List.to_seq sorted))) in
  Hunt_unit.check_eq ~show:Bson.to_string ~equal:Bson.equal what ~expected:(Bson.get (of_json (Printf.sprintf {|{"l": %s}|} expected)) "l" |> Option.get) ~got

let%test_unit "a score goes from stage to stage" =
  let set = Printf.sprintf {|{"$set": {"s": %s}}|} score in
  gives "a field" [ set; {|{"$limit": 1}|} ] {|[{"_id": 1, "x": 1, "s": 1.5}]|};
  gives "after others" [ {|{"$project": {"x": 1, "_id": 0}}|}; {|{"$replaceWith": {"y": "$x"}}|}; {|{"$unset": "z"}|}; set; {|{"$limit": 1}|} ] {|[{"y": 1, "s": 1.5}]|};
  gives "the best first" [ Printf.sprintf {|{"$sort": {"any": %s}}|} score; {|{"$project": {"x": 1}}|}; {|{"$limit": 1}|} ] {|[{"_id": 3, "x": 1}]|};
  gives "in a group" [ Printf.sprintf {|{"$group": {"_id": "$x", "s": {"$sum": %s}}}|} score; {|{"$sort": {"_id": 1}}|} ] {|[{"_id": 0, "s": 2.5}, {"_id": 1, "s": 5.0}]|};
  gives "in parts" [ Printf.sprintf {|{"$facet": {"a": [%s, {"$skip": 2}]}}|} set ] {|[{"a": [{"_id": 3, "x": 1, "s": 3.5}]}]|}

let%test_unit "nobody sees it who does not ask" =
  let set = Printf.sprintf {|{"$set": {"s": %s}}|} score in
  gives "the root" [ {|{"$replaceWith": {"d": "$$ROOT"}}|}; {|{"$limit": 1}|}; set ] {|[{"d": {"_id": 1, "x": 1}, "s": 1.5}]|};
  gives "a list of them" [ set; {|{"$limit": 1}|}; {|{"$group": {"_id": null, "d": {"$push": "$$ROOT"}}}|} ] {|[{"_id": null, "d": [{"_id": 1, "x": 1, "s": 1.5}]}]|};
  gives "the fields" [ set; {|{"$limit": 1}|}; {|{"$project": {"f": {"$objectToArray": "$$CURRENT"}}}|}; {|{"$project": {"n": {"$size": "$f"}}}|} ] {|[{"_id": 1, "n": 3}]|};
  gives "what is grouped has none" [ {|{"$group": {"_id": null}}|}; set ] {|[{"_id": null}]|};
  gives "nor what $redact lets through" [ {|{"$redact": "$$KEEP"}|}; {|{"$limit": 1}|}; set ] {|[{"_id": 1, "x": 1}]|}

let%fixture match_ condition = Bson.doc [ ("$match", condition) ]

(* what is asked of the collection itself *)
let%fixture asked_of_order ?vars stages condition = (fst (split (compile ?vars (List.map Ejson.of_string stages @ [ match_ (Ejson.of_string condition) ])))).selector

let%test_unit "what goes before a stage, and what does not" =
  Calendar.now := (fun () -> 0L);
  let is how expected condition stages =
    Hunt_unit.check_eq (String.concat " " (condition :: how :: stages)) ~show:Bson.to_string ~expected:(Ejson.of_string expected) ~got:(asked_of_order stages condition)
  in
  let goes condition = is "before" condition condition and waits condition = is "behind" "{}" condition in
  let made = [ {|{"$set": {"o.q": {"$abs": "$a"}}}|} ] and deeper = [ {|{"$set": {"o.q.r": {"$abs": "$a"}}}|} ] in
  (* above the place of a change, at it, and below it *)
  List.iter (fun condition -> waits condition made; waits condition deeper)
    [ {|{"o": 1}|}; {|{"o.q": 1}|}; {|{"o.q.r": 1}|}; {|{"o.q.r.s": 1}|}; {|{"o": {"$elemMatch": {"t": 1}}}|}; {|{"$expr": {"$eq": ["$o", 1]}}|}; {|{"$expr": {"$isArray": "$o"}}|};
      {|{"o.": 1}|} ];
  (* beside it *)
  List.iter (fun condition -> goes condition made; goes condition deeper)
    [ {|{"o.t": 1}|}; {|{"o.qq": 1}|}; {|{"o.t.q": {"$gt": 1}}|}; {|{"a": 1}|}; {|{"oo": null}|}; {|{"o.t": {"$exists": false}}|}; {|{"o.t": {"$ne": 1}}|}; {|{"$expr": {"$gt": ["$o.t", 1]}}|};
      {|{"$or": [{"o.t": 1}, {"a": null}]}|} ];
  goes {|{"o.q.s": 1}|} deeper;
  waits {|{"o.q.s": 1}|} made;
  (* who asks for nothing finds it in a document that was none, and a number can be that of an element *)
  List.iter (fun condition -> waits condition made)
    [ {|{"o.t": null}|}; {|{"o.t": {"$ne": null}}|}; {|{"o.t": {"$in": [1, null]}}|}; {|{"o.t": {"$lte": null}}|}; {|{"o.0.t": 1}|}; {|{"$nor": [{"o.t": 1}, {"o.t": null}]}|} ];
  (* where nothing is made in it, it is what it was *)
  let hidden = [ {|{"$unset": "o.q"}|} ] in
  List.iter (fun condition -> goes condition hidden)
    [ {|{"o.t": 1}|}; {|{"o.t": null}|}; {|{"o.t": {"$ne": null}}|}; {|{"o": {"$exists": true}}|}; {|{"o": {"$size": 2}}|}; {|{"$expr": {"$isArray": "$o"}}|} ];
  List.iter (fun condition -> waits condition hidden) [ {|{"o.q": 1}|}; {|{"o.q": null}|}; {|{"o": {"t": 1}}|}; {|{"o.0.t": 1}|}; {|{"o": null}|} ];
  List.iter (fun parent -> waits {|{"o.t": 1}|} [ parent ])
    [ {|{"$unset": "o"}|}; {|{"$set": {"o": "$a.b"}}|}; {|{"$project": {"a": 1}}|}; {|{"$project": {"o.q": 1}}|}; {|{"$project": {"o": {"t": "$a"}}}|}; {|{"$replaceRoot": {"newRoot": "$o"}}|} ];
  goes {|{"o.t": 1}|} [ {|{"$project": {"o.t": 1, "o.q": "$a"}}|} ];
  goes {|{"o.t": 1}|} [ {|{"$project": {"o": 1, "p": "$o.q"}}|} ];
  goes {|{"_id.t": 1}|} [ {|{"$project": {"o.t": 1}}|} ];
  let apart = [ {|{"$unwind": "$o.l"}|} ] and numbered = [ {|{"$unwind": {"path": "$o.l", "includeArrayIndex": "o.n"}}|} ] in
  goes {|{"o.t": 1}|} apart;
  goes {|{"o.ll": 1}|} apart;
  waits {|{"o.l": 1}|} apart;
  waits {|{"o.l.t": 1}|} apart;
  waits {|{"o": {"$type": "object"}}|} apart;
  waits {|{"o.t": 1}|} numbered;
  (* who draws by chance does so where that was written, but others go by *)
  let chance = {|{"$expr": {"$lt": [{"$rand": {}}, 0.5]}}|} in
  List.iter
    (fun stages -> List.iter (fun condition -> waits condition stages) [ {|{"$sampleRate": 0.5}|}; chance; Printf.sprintf {|{"$or": [{"a": 1}, %s]}|} chance ];
      is "in part" {|{"a": 1}|} {|{"a": 1, "$sampleRate": 0.5}|} stages)
    [ apart; hidden; made; [ {|{"$sort": {"b": 1}}|} ]; [ {|{"$lookup": {"from": "others", "localField": "a", "foreignField": "a", "as": "f"}}|} ] ];
  goes {|{"a": 1}|} [ {|{"$set": {"r": {"$rand": {}}}}|} ];
  waits {|{"o.t": 1}|} [ {|{"$lookup": {"from": "others", "localField": "a", "foreignField": "a", "as": "o.found"}}|} ];
  (* where a field was that has got another name *)
  let was expected condition stage = is "before" expected condition [ stage ] in
  let named = {|{"$project": {"n": "$a", "o": "$o", "t": "$o.t", "m.n": "$a", "e": {"n": "$a"}}}|} and set = {|{"$set": {"a": "$o", "o": "$a", "b": "$b"}}|} in
  was {|{"a": 1}|} {|{"n": 1}|} named;
  was {|{"a.0.x": {"$exists": false}}|} {|{"n.0.x": {"$exists": false}}|} named;
  was {|{"$or": [{"a": null}, {"o.t": {"$gt": 1}, "_id": {"$type": 2}}]}|} {|{"$or": [{"n": null}, {"o.t": {"$gt": 1}, "_id": {"$type": 2}}]}|} named;
  was {|{"o": 1, "a": 2, "b": 3, "c": 4}|} {|{"a": 1, "o": 2, "b": 3, "c": 4}|} set;
  was {|{"$and": [{"a": 1}, {"a": {"$ne": 2}}]}|} {|{"n": 1, "$and": [{"n": {"$ne": 2}}]}|} named;
  was {|{"a": 1}|} {|{"n": 1}|} {|{"$set": {"n": {}, "n": "$a"}}|};
  waits {|{"n": 1}|} [ {|{"$set": {"n": "$a", "n": {}}}|} ];
  List.iter (fun condition -> waits condition [ named ])
    [ {|{"t": 1}|}; {|{"m.n": 1}|}; {|{"e.n": 1}|}; {|{"e": 1}|}; {|{"nn": 1}|}; {|{"$or": [{"n": 1}, {"t": 1}]}|}; {|{"$expr": {"$eq": ["$n", 1]}}|} ];
  List.iter (fun variable -> waits {|{"n": 1}|} [ Printf.sprintf {|{"$set": {"n": "%s"}}|} variable ]) [ "$$ROOT"; "$$CURRENT"; "$$CURRENT.a"; "$$NOW" ];
  (* a client can say that a field is one of something else *)
  let elsewhere = Vars.make [ ("CURRENT", ref (Ejson.of_string {|{"a": 5}|})) ] in
  Hunt_unit.check_eq "of another document" ~show:Bson.to_string ~expected:(Ejson.of_string "{}") ~got:(asked_of_order ~vars:elsewhere [ {|{"$set": {"n": "$a"}}|} ] {|{"n": 5}|});
  (* and behind a group what is asked of its key *)
  let by id = Printf.sprintf {|{"$group": {"_id": %s, "a": {"$sum": 1}}}|} id in
  was {|{"a": 1}|} {|{"_id": 1}|} (by {|"$a"|});
  was {|{"a.b": {"$in": [1, null]}}|} {|{"_id.b": {"$in": [1, null]}}|} (by {|"$a"|});
  was {|{"a": 1, "b.c": {"$not": {"$gte": 5}}}|} {|{"_id.x": 1, "_id.y.c": {"$not": {"$gte": 5}}}|} (by {|{"x": "$a", "y": "$b"}|});
  was {|{"a": {"$ne": null}}|} {|{"_id": {"$ne": null}}|} {|{"$sortByCount": "$a"}|};
  List.iter (fun condition -> waits condition [ by {|"$a"|} ])
    [ {|{"a": 1}|}; {|{"_id": {"$exists": false}}|}; {|{"_id": {"$type": "int"}}|}; {|{"_id": {"$regex": "x"}}|}; {|{"_id": {"$regularExpression": {"pattern": "x", "options": ""}}}|};
      {|{"_id": {"$in": [{"$regularExpression": {"pattern": "x", "options": ""}}]}}|};
      {|{"$expr": {"$eq": ["$_id", null]}}|}; {|{"$expr": {"$lt": [{"$rand": {}}, 0.5]}}|}; {|{"$or": [{"_id": 1}, {"a": 1}]}|} ];
  List.iter (fun id -> waits {|{"_id.x": 1}|} [ by id ]) [ {|{"x": {"$abs": "$a"}}|}; {|{"y": "$a"}|}; {|{"x": "$a.b"}|}; {|{"x": {"y": "$a"}}|}; {|{"$ifNull": ["$a", 1]}|}; "null" ];
  waits {|{"_id": {"x": 1}}|} [ by {|{"x": "$a"}|} ];
  waits {|{"_id.$abs": 1}|} [ by {|{"$abs": "$a"}|} ];
  waits {|{"_id": 0}|} [ {|{"$bucket": {"groupBy": "$a", "boundaries": [0, 5]}}|} ];
  is "in part" {|{"a": 1}|} {|{"_id": 1, "a": {"$gt": 5}}|} [ by {|"$a"|} ];
  (* what is true of the rest of a document where that is only so if it was of the whole *)
  let less = [ {|{"$redact": {"$cond": [{"$eq": ["$t", 1]}, "$$PRUNE", "$$DESCEND"]}}|} ] in
  List.iter (fun condition -> goes condition less)
    [ {|{"o.t": 1}|}; {|{"o.t": {"$gt": 1, "$lte": 5}}|}; {|{"o.t": {"$in": [1, "x"]}}|}; {|{"$or": [{"a": 1}, {"$and": [{"o.t": 1}, {"b": 2}]}]}|} ];
  List.iter (fun condition -> waits condition less)
    [ {|{"o.t": null}|}; {|{"o.t": {"$ne": 1}}|}; {|{"o.t": {"$gt": 1, "$ne": 5}}|}; {|{"o": {"t": 1}}|}; {|{"o": [1]}|}; {|{"o.0": 1}|}; {|{"o.t": {"$exists": false}}|};
      {|{"o": {"$size": 1}}|}; {|{"o.t": {"$not": {"$gt": 1}}}|}; {|{"$nor": [{"a": 1}]}|}; {|{"$or": [{"a": 1}, {"o.t": null}]}|}; {|{"$expr": {"$eq": ["$a", 1]}}|};
      {|{"o.t": {"$gte": {"$minKey": 1}}}|} ];
  is "in part" {|{"a": 1}|} {|{"a": 1, "o.t": null}|} less;
  (* those that follow are asked, too *)
  let more = [ {|{"$unionWith": {"coll": "others", "pipeline": [{"$limit": 3}]}}|} ] in
  goes {|{"o.t": null}|} more;
  goes {|{"o.t": 1}|} (more @ [ {|{"$unionWith": "others"}|} ] @ hidden);
  waits {|{"$sampleRate": 0.5}|} more;
  (* before all of them, or as far as it can *)
  goes {|{"o.t": 1}|} (made @ apart @ hidden);
  waits {|{"o.t": 1}|} ({|{"$set": {"o.t": 1}}|} :: made)

(* one $sort at most, since of two only the last counts *)
let%fixture rec stages_of_order n =
  if n > 0 then stage () :: stages_of_order (n - 1)
  else if Random.bool () then []
  else Bson.doc [ ("$sort", Bson.doc [ (pick [ "o.t"; "o.l"; "o.q.t"; "o"; "a"; "_id" ], Bson.Int (pick [ 1; -1 ])) ]) ] :: List.init (Random.int 2) (fun _ -> stage ())

let%fixture rec condition_of_order depth =
  let scalar () : Bson.t = pick [ Bson.Null; Int 1; Int 2; Bson.str "x"; Int 1 ] in
  match Random.int (if depth = 0 then 10 else 13) with
  | 0 | 1 | 2 -> Bson.doc [ (path (), scalar ()) ]
  | 3 -> Bson.doc [ (path (), Bson.doc [ (pick [ "$gt"; "$lte"; "$ne"; "$gte" ], scalar ()) ]) ]
  | 4 -> Bson.doc [ (path (), Bson.doc [ ("$exists", Bson.bool (Random.bool ())) ]) ]
  | 5 -> Bson.doc [ (path (), Bson.doc [ (pick [ "$in"; "$nin" ], Bson.array [ scalar (); scalar () ]) ]) ]
  | 6 -> Bson.doc [ (path (), Bson.doc [ pick [ ("$size", Bson.Int 1); ("$type", Bson.str (pick [ "object"; "array"; "int"; "null" ])); ("$elemMatch", Bson.doc [ ("t", scalar ()) ]) ] ]) ]
  | 7 -> Bson.doc [ (path (), Bson.doc [ ("$not", Bson.doc [ ("$gt", scalar ()) ]) ]) ]
  | 8 | 9 ->
    let at = Bson.str ("$" ^ path ()) in
    let of_it = pick [ at; Bson.doc [ ("$type", at) ]; Bson.doc [ ("$ifNull", Bson.array [ at; Int 1 ]) ] ] in
    Bson.doc [ ("$expr", Bson.doc [ (pick [ "$eq"; "$gt"; "$ne" ], Bson.array [ of_it; pick [ Bson.Int 1; Bson.str "missing"; Bson.array []; Null ] ]) ]) ]
  | _ -> Bson.doc [ (pick [ "$and"; "$or"; "$nor" ], Bson.array (List.init (1 + Random.int 2) (fun _ -> condition_of_order (depth - 1)))) ]

let%test_unit "whatever goes before whatever, the answer stays [budget 600ms: 6,000 pipelines by chance]" =
  Random.init 5;
  let gone = ref 0 and found = ref 0 and others = List.init 4 (fun k -> Bson.doc [ ("_id", Bson.Int k); ("k", value 1) ]) in
  let host = among (fun _ -> List.to_seq others) in
  for _ = 1 to 6000 do
    let docs = List.init 12 document and stages = stages_of_order (1 + Random.int 2) @ [ match_ (condition_of_order 2) ] in
    let run stages docs = run ~host (compile stages) (List.to_seq docs) in
    (* One alone has nothing to go before. Where one fails, that can be for a document that nobody wants. *)
    match List.fold_left (fun docs stage -> run [ stage ] docs) docs stages with
    | exception Refused.Refused _ -> ()
    | expected ->
      let got = run stages docs in
      if (fst (split (compile stages))).selector <> Bson.Document [] then incr gone;
      if expected <> [] then incr found;
      Hunt_unit.check_eq (String.concat ", " (List.map Bson.to_string stages) ^ " of " ^ String.concat "\n" (List.map Bson.to_string docs))
        ~show:(fun docs -> String.concat "\n" (List.map Bson.to_string docs)) ~equal:(List.equal Bson.same) ~expected ~got
  done;
  Hunt_unit.check (Printf.sprintf "%d of them went before, and %d found something" !gone !found) (!gone > 2000 && !found > 2000)

let paths t = Option.map (List.filter (( != ) Scored.field)) (paths ?asked:t.asked t.stages)

(* a path with .? behind it asks only what is there *)
let%fixture said () =
  let one path = if String.ends_with ~suffix:Path.kind path then String.sub path 0 (String.length path - 1) ^ "?" else path in
  function None -> "all" | Some paths -> String.concat " " (List.map one paths)

let%test_unit "what several stages read" =
  let reads expected stages =
    let stages = List.map Ejson.of_string stages in
    Hunt_unit.check_eq (String.concat " " (List.map Bson.to_string stages)) ~show:Fun.id ~expected ~got:((said ()) (paths (compile stages)))
  in
  let by = {|{"$group": {"_id": "$a", "n": {"$sum": "$c"}}}|} in
  reads "a c" [ by ];
  (* what has been made does not matter, but whether there was something in its place *)
  reads "a.? b c" [ {|{"$set": {"a": {"$abs": "$b"}}}|}; by ];
  reads "a.? c" [ {|{"$unset": "a"}|}; by ]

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

let%test_unit "a $sort goes if a $group behind it gives the same in any order" =
  let left stages = List.map (fun (stage, _) -> fst (List.hd (Bson.fields stage))) (fst (counted (compile (List.map Ejson.of_string stages)))) in
  let names = String.concat " " in
  let is what expected stages = Hunt_unit.check_eq what ~show:Fun.id ~expected ~got:(names (left stages)) in
  let sort = {|{"$sort": {"a": 1}}|} and by fold = Printf.sprintf {|{"$group": {"_id": "$k", "n": %s}}|} fold in
  List.iter (fun fold -> is fold "$group" [ sort; by fold ])
    [ {|{"$sum": 1}|}; {|{"$avg": "$a"}|}; {|{"$min": "$a"}|}; {|{"$max": "$a"}|}; {|{"$stdDevPop": "$a"}|}; {|{"$addToSet": "$a"}|}; {|{"$count": {}}|} ];
  (* the first one in an order is the least one *)
  List.iter (fun fold -> is fold "$group" [ sort; by fold ])
    [ {|{"$first": "$a"}|}; {|{"$last": {"x": "$$ROOT"}}|}; {|{"$firstN": {"input": "$a", "n": 2}}|}; {|{"$lastN": {"n": 2, "input": "$a"}}|} ];
  List.iter (fun fold -> is fold "$sort $group" [ sort; by fold ])
    [ {|{"$push": "$a"}|}; {|{"$mergeObjects": "$a"}|}; {|{"$first": {"$divide": [1, "$a"]}}|}; {|{"$first": {"x": {"$abs": "$a"}}}|} ];
  is "for some of them" "$sort $group" [ sort; {|{"$group": {"_id": "$k", "n": {"$first": "$a"}, "l": {"$push": "$a"}}}|} ];
  is "behind others" "$set $match $group" [ sort; {|{"$set": {"b": 1}}|}; {|{"$match": {"b": {"$gt": 0}}}|}; by {|{"$sum": 1}|} ];
  is "with a limit" "$sort $limit $group" [ sort; {|{"$limit": 3}|}; by {|{"$sum": 1}|} ];
  is "with nothing behind it" "$sort" [ sort ];
  (* of these no two can be in one document *)
  is "that refuses some" "$sort $group" [ {|{"$sort": {"a": 1, "b": 1}}|}; by {|{"$sum": 1}|} ]

let goes_one_by_one t = List.for_all (fun stage -> match stage.kind with Match _ | Change _ | Unwind _ -> true | _ -> stage.name = "$redact") t.stages
