open Burrow
open Query

type purpose = Find | Count | Distinct of string | Change of { change : Stages.change; returns : bool }

type t = {
  purpose : purpose;
  base : (Engine.t * Engine.collection) option;
  looks_for : Stages.asked;
  selector : Bson.t;
  staged : Staged.t option;
  near : bool;
  rest : Bson.t list;
  output : Bson.t option;
  single : Grouping.single option;
  wanted : Calculation.wanted option;
  facets : Aggregate.facets option;
}

let nothing = Bson.Document []
let writes = function Bson.Document [ (("$out" | "$merge"), _) ] -> true | _ -> false

let on_id c = Option.value ~default:Key.id (Engine.on_id c)

let in_collection (ask : Ask.t) name found ~vars ?(purpose = Find) ?hint ?min ?max ?(sort = nothing) ?(skip = 0) ?limit ?(fields = nothing) selector =
  let sort = Hint.order hint sort and tx = Ask.tx ask in
  let scored = Scored.is_asked sort || Scored.is_asked fields in
  let looks_for kind on_id hint : Stages.asked = { ns = Ask.namespace ask name; kind; on_id; vars; selector; sort; skip; limit; fields; hint; min; max; scored } in
  match found with
  | None ->
    if purpose = Find then Reading.no_texts ask name selector;
    { purpose; base = None; looks_for = looks_for Kind.ordinary Key.id None; selector; staged = None; near = false; rest = []; output = None; single = None;
      wanted = None; facets = None }
  | Some (_, c) ->
    Hint.check_for hint selector;
    let looks_for = looks_for (Engine.kind c) (on_id c) (Hint.name ?tx c hint) in
    let single, wanted =
      match purpose with
      | Distinct key -> (Some (Grouping.of_values key), Some (Calculation.Values (Distinct.path key)))
      | Count -> (None, Some How_many)
      | Find | Change _ -> (None, None)
    in
    { purpose; base = found; looks_for; selector; staged = None; near = false; rest = []; output = None; single; wanted; facets = None }

(* MongoDB shows what is in the documents, and not how that was said *)
let shown_fields (fields : Bson.t) : Bson.t =
  let plain = Bson.fields fields and truth (v : Bson.t) : Bson.t = match v with Int _ | Int64 _ | Float _ -> Bool (Expr.truthy v) | v -> v in
  let includes = List.exists (fun (name, v) -> name <> "_id" && truth v = Bool true) plain in
  Document ((if includes && Bson.get fields "_id" = None then [ ("_id", Bson.Bool true) ] else []) @ List.map (fun (name, v) -> (name, truth v)) plain)

let in_pipeline (ask : Ask.t) (e, c) ~vars ?hint ?sort stages =
  let output = List.find_opt writes stages in
  let staged = Staged.make ask (e, c) ~vars ?hint ?sort (List.filter (fun stage -> not (writes stage)) stages) in
  let pipeline = Staged.compile ask staged in
  let first, behind = Aggregate.split pipeline in
  let by_score = Scored.is_asked first.sort in
  let scored = by_score || Aggregate.scored pipeline in
  let fields, rest =
    match List.map fst (fst (Aggregate.counted behind)) with
    | [] -> (nothing, [])
    (* it tells how far away each of them is, which is a part of the search *)
    | Document [ ("$geoNear", _) ] :: others -> (nothing, others)
    | Document [ ("$project", fields) ] :: others when not (by_score && Scored.is_asked fields) -> (shown_fields fields, others)
    | stages -> ((if scored then nothing else Staged.needed behind), stages)
  in
  let sort = match staged.sort with Some natural when first.sort = nothing -> natural | _ -> first.sort in
  let looks_for : Stages.asked =
    { ns = Ask.namespace ask (Engine.name staged.base); kind = Engine.kind staged.base; on_id = on_id staged.base; vars; selector = first.selector; sort;
      skip = first.skip; limit = first.limit; fields; hint = staged.hint; min = None; max = None; scored }
  in
  let is_all = first.skip = 0 && first.limit = None in
  let single = if is_all && not scored then Option.map fst (Aggregate.single behind (Sorter.of_find ~vars sort)) else None in
  let wanted = if is_all && not scored then Calculation.wanted behind else None in
  let facets = if Text_index.is_asked_in first.selector then None else Aggregate.facets ~vars ~find:first behind in
  { purpose = Find; base = Some (e, staged.base); looks_for; selector = first.selector; staged = Some staged; near = Aggregate.is_near pipeline; rest; output;
    single; wanted; facets }

let some_limit = function Some 0 | None -> None | limit -> limit

let of_command (ask : Ask.t) =
  let cmd = ask.cmd in
  let doc = Fields.object_ cmd and hint = Bson.get cmd "hint" and name = Ask.collection ask in
  let found = Ask.existing ask name in
  let vars = Ask.vars ask ?of_:found cmd in
  let skip = Fields.number cmd "skip" and sort = doc "sort" in
  Hint.check hint;
  let look ?purpose ?min ?max ?sort ?skip ?limit ?fields ?(stages = fun stages -> stages) selector =
    match found with
    | Some (e, c) when Engine.is_view c ->
      let natural = match sort with Some sort when Hint.is_natural sort -> Some sort | _ -> None in
      in_pipeline ask (e, c) ~vars ?hint ?sort:natural (stages (Aggregate.of_find ?sort ?skip ?limit ?fields selector))
    | _ -> in_collection ask name found ~vars ?purpose ?hint ?min ?max ?sort ?skip ?limit ?fields selector
  in
  match ask.name with
  | "aggregate" -> (
    let stages = Fields.list cmd "pipeline" in
    match found with
    | Some there -> in_pipeline ask there ~vars ?hint stages
    | None ->
      let pipeline = Aggregate.compile ~vars stages in
      if Aggregate.is_near pipeline then Nearby.no_collection (Ask.namespace ask name);
      let first = fst (Aggregate.split pipeline) in
      in_collection ask name None ~vars ~sort:first.sort ~skip:first.skip ?limit:first.limit first.selector)
  | "find" ->
    if Reading.check_find ask found then Ask.refuse_option "returnKey";
    let min, max = Hint.keys cmd in
    look ?min ?max ~sort ?skip ?limit:(some_limit (Fields.number cmd "limit")) ~fields:(Reading.shown cmd) (doc "filter")
  | "count" ->
    let limit = some_limit (Option.map abs (Option.bind (Bson.get cmd "limit") Fields.whole)) in
    look ~purpose:Count ?skip ?limit ~stages:(fun stages -> stages @ [ Bson.doc [ ("$count", Bson.str "n") ] ]) (doc "query")
  | "distinct" -> look ~purpose:(Distinct (Option.value ~default:"" (Fields.text cmd "key"))) (doc "query")
  | _ ->
    let change : Stages.change = if Fields.flag cmd "remove" then Delete { multi = false } else Update { upsert = Fields.flag cmd "upsert" } in
    look ~purpose:(Change { change; returns = true }) ~sort ~fields:(doc "fields") ~limit:1 (doc "query")

let is_multi statement = match Bson.get statement "limit" with Some limit -> Bson.as_float limit <> Some 1. | None -> Fields.flag statement "multi"

let of_statement (ask : Ask.t) s =
  let name = Ask.collection ask in
  let found = Ask.existing ask name in
  let multi = is_multi s in
  let change : Stages.change = if Fields.there s "u" then Update { upsert = Fields.flag s "upsert" } else Delete { multi } in
  let purpose = Change { change; returns = false } and limit = if multi then None else Some 1 in
  in_collection ask name found ~vars:(Ask.vars ask ?of_:found s) ~purpose ?hint:(Bson.get s "hint") ~sort:(Fields.object_ s "sort") ?limit (Fields.object_ s "q")

let plan (ask : Ask.t) t =
  let { Stages.vars; sort; skip; limit; hint; min; max; _ } = t.looks_for in
  Option.bind t.base (fun (e, c) ->
      Engine.plan e ?tx:(Ask.tx ask) ?hint ?min ?max ~vars ~sort ~skip ?limit ?single:t.single ?wanted:t.wanted ?facets:t.facets c t.selector)

let in_full t (plan : Stages.plan option) =
  match plan with
  | Some { text = Some { words = { search; _ }; _ }; _ } ->
    { t with looks_for = { t.looks_for with selector = Parsed.in_place_of_text ("$text", search.in_full) t.looks_for.selector } }
  | _ -> t

let stages t ?work plan =
  match t.purpose with
  | Find | Distinct _ -> Stages.find ?work t.looks_for plan
  | Count -> Stages.count ?work t.looks_for plan
  | Change { change; returns } -> Stages.change ?work ~returns t.looks_for change plan
