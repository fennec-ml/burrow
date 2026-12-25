open Burrow
open Query

type t = {
  ns : string;
  of_ : Engine.collection;
  base : Engine.collection;
  view : Bson.t list;
  raw : bool;
  stages : Bson.t list;
  vars : Vars.t;
  sort : Bson.t option;
  hint : string option;
}

let is_made ask c = Engine.is_view c || Ask.is_raw ask c

(* What an index asks for that was named is about the collection: so it comes before the stages of a view. *)
let make (ask : Ask.t) (e, c) ~vars ?hint ?(sort = Bson.Document []) stages =
  let tx = Ask.tx ask in
  let base, view = Engine.below e ?tx c in
  let order = Hint.order hint sort in
  { ns = Ask.namespace ask (Engine.name c); of_ = c; base; view; raw = Ask.is_raw ask c; stages; vars;
    sort = (if Hint.is_natural order then Some order else None); hint = Hint.name ?tx base hint }

(* a view of what a server knows of a collection *)
let is_of_statistics t = match t.view with Document [ (("$collStats" | "$indexStats" | "$planCacheStats"), _) ] :: _ -> true | _ -> false

let compile (ask : Ask.t) t =
  let is_series = Kind.is_series (Engine.kind t.base) in
  Fusion.check_measured ~own:(is_series && not t.raw) ~is_measured:(Fun.const false) t.stages;
  let indexes = Engine.indexes ?tx:(Ask.tx ask) t.base in
  let behind = is_of_statistics t in
  let view = if behind then List.tl t.view else t.view in
  let pipeline = Aggregate.compile ~vars:t.vars ~indexes ~from:(Engine.name t.of_) ~view ~behind t.stages in
  if is_series && Aggregate.is_by_text pipeline then Text_index.not_first ();
  pipeline

(* What reads the documents more than once has to know them by their name, and that is the one of the view. *)
let for_engine t = if Fusion.is_in t.stages then (t.of_, t.stages) else (t.base, t.view @ t.stages)

let at_a_time = 1000

(* what the stages make of what is read in parts *)
let through (ask : Ask.t) from stages =
  let some () = Engine.next ?tx:(Ask.tx ask) ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) from at_a_time in
  let part () = if Engine.at_end from then None else Some (stages (some ()), ()) in
  Seq.concat_map List.to_seq (Seq.unfold part ())

let over_statistics (ask : Ask.t) e t =
  match Sources.of_ ask ~vars:t.vars (Some (Engine.name t.base)) (t.view @ t.stages) with
  | Some (docs, stages) -> Engine.aggregate_over e ?tx:(Ask.tx ask) ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) ~vars:t.vars ~behind:true docs stages
  | None -> []

let buckets e t = Engine.raw_buckets e ?sort:t.sort t.base

let over_buckets (ask : Ask.t) e t =
  Engine.aggregate_over e ?tx:(Ask.tx ask) ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) ~vars:t.vars (through ask (buckets e t) Fun.id) t.stages

(* what the engine does not read by itself *)
let apart ask e t = if t.raw then Some (over_buckets ask e t) else if is_of_statistics t then Some (over_statistics ask e t) else None
let is_apart t = t.raw || is_of_statistics t

let all (ask : Ask.t) e t =
  match apart ask e t with
  | Some docs -> docs
  | None -> let c, stages = for_engine t in Engine.aggregate e ?tx:(Ask.tx ask) ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) ?hint:t.hint ~vars:t.vars ?sort:t.sort c stages

let all_encoded (ask : Ask.t) e t =
  match apart ask e t with
  | Some docs -> List.map Limits.encode_made docs
  | None -> let c, stages = for_engine t in Engine.aggregate_encoded e ?tx:(Ask.tx ask) ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) ?hint:t.hint ~vars:t.vars ?sort:t.sort c stages

let during ask t all = Batches.during (Batches.pipeline ask t.ns) ~understood:(fun () -> ignore (compile ask t)) all
let results ask e t = during ask t (fun () -> all ask e t)
let encoded ask e t f = during ask t (fun () -> f (all_encoded ask e t))

let needed rest : Bson.t =
  match (Aggregate.copied rest, Aggregate.fields rest) with
  | Some projection, _ -> Projection.to_bson projection
  | None, Some names -> Projection.to_bson (Projection.only names)
  | None, None -> Document []

(* If the stages take one document after the other: what a query finds first, how it is read, and what is left to be done with it. *)
let in_parts (ask : Ask.t) e t =
  let found (first : Aggregate.find) rest =
    let sort = match t.sort with Some natural when first.sort = Document [] -> natural | _ -> first.sort in
    let fields, only = match Aggregate.copied rest with Some shown -> (Some (Projection.to_bson shown), None) | None -> (None, Aggregate.paths rest) in
    Engine.cursor e ?tx:(Ask.tx ask) ?hint:t.hint ~vars:t.vars ~sort ~skip:first.skip ?limit:first.limit ?fields ?only ~through:rest t.base first.selector
  in
  let whole = compile ask t in
  if is_of_statistics t then None
  else if t.raw then if Aggregate.goes_one_by_one whole then Some (None, buckets e t, whole) else None
  (* only who has seen all measurements knows which one is the nearest *)
  else if Aggregate.is_near whole && Kind.is_series (Engine.kind t.base) then None
  else
    let first, rest = Aggregate.split whole in
    if Aggregate.goes_one_by_one rest then Some (Some first, found first rest, rest) else None

let cursor ask e t : Cursors.source =
  match in_parts ask e t with
  | Some (Some first, from, rest) when Aggregate.(is_empty rest || copied rest <> None) -> Cursors.found from ~limit:first.limit first.selector
  | Some (_, from, rest) -> Piped { from; through = rest; coming = []; over = []; wrong = None }
  | None -> Ready { rest = during ask t (fun () -> all_encoded ask e t) }

let read ask e t () =
  match in_parts ask e t with
  | None -> List.to_seq (all ask e t) ()
  | Some (_, from, rest) -> through ask from (fun some -> Aggregate.run rest (List.to_seq some)) ()
