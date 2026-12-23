open Burrow
open Query

type t = { ns : string; base : Engine.collection; stages : Bson.t list; sort : Bson.t option; hint : string option }

(* What an index asks for that was named is about the collection: so it comes before the stages of a view. *)
let make (ask : Ask.t) (e, c) ?hint ?(sort = Bson.Document []) stages =
  let tx = Ask.tx ask in
  let base, below = Engine.below e ?tx c in
  let order = Hint.order hint sort in
  let first = Aggregate.of_find (Hint.within ?tx base hint (Document [])) in
  { ns = Ask.namespace ask (Engine.name c); base; stages = first @ below @ stages; sort = (if Hint.is_natural order then Some order else None); hint = Hint.name ?tx base hint }

let compile (ask : Ask.t) ?vars t = Aggregate.compile ?vars ~indexes:(Engine.indexes ?tx:(Ask.tx ask) t.base) t.stages

let all (ask : Ask.t) e ?vars t =
  Engine.aggregate e ?tx:(Ask.tx ask) ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) ?hint:t.hint ?vars ?sort:t.sort t.base t.stages

let results ask e ?vars t =
  Batches.during ("aggregate command on namespace: " ^ t.ns) ~understood:(fun () -> ignore (compile ask ?vars t)) (fun () -> all ask e ?vars t)

let needed rest : Bson.t =
  let shown name shown = (name, Bson.Int (if shown then 1 else 0)) in
  match Aggregate.fields rest with
  | None -> Document []
  | Some names -> Document (shown "_id" (List.mem "_id" names) :: List.map (fun name -> shown name true) (List.filter (( <> ) "_id") names))

let cursor (ask : Ask.t) e ?vars t : Cursors.source =
  let first, rest = Aggregate.split (compile ask ?vars t) in
  if Aggregate.goes_one_by_one rest then begin
    let sort = match t.sort with Some natural when first.sort = Document [] -> natural | _ -> first.sort in
    let scored = Aggregate.scored rest and fields = needed rest in
    let from = Engine.cursor e ?hint:t.hint ?vars ~sort ~skip:first.skip ?limit:first.limit ~fields ~scored t.base first.selector in
    if Aggregate.is_empty rest then Cursors.found from ~limit:first.limit first.selector else Piped { from; through = rest; over = [] }
  end
  else Ready { rest = List.map Limits.encode_made (results ask e ?vars t) }
