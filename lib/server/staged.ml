open Burrow
open Query

type t = { ns : string; base : Engine.collection; stages : Bson.t list; sort : Bson.t option; hint : string option }

(* What an index asks for that was named is about the collection: so it comes before the stages of a view. *)
let make (ask : Ask.t) (e, c) ?hint ?(sort = Bson.Document []) stages =
  let tx = Ask.tx ask in
  let base, below = Engine.below e ?tx c in
  let order = Hint.order hint sort in
  let first = Aggregate.of_find (Hint.within ?tx base hint (Document [])) in
  { ns = Ask.namespace ask (Engine.name c); base; stages = first @ below @ stages; sort = (if Hint.is_natural order then Some order else None);
    hint = Hint.name ?tx base hint }

let compile (ask : Ask.t) ?vars t = Aggregate.compile ?vars ~indexes:(Engine.indexes ?tx:(Ask.tx ask) t.base) t.stages

let all (ask : Ask.t) e ?vars t =
  Engine.aggregate e ?tx:(Ask.tx ask) ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) ?hint:t.hint ?vars ?sort:t.sort t.base t.stages

let results ask e ?vars t =
  Batches.during (Batches.command "aggregate" t.ns) ~understood:(fun () -> ignore (compile ask ?vars t)) (fun () -> all ask e ?vars t)

let needed rest : Bson.t =
  let shown name shown = (name, Bson.Int (if shown then 1 else 0)) in
  match Aggregate.fields rest with
  | None -> Document []
  | Some names -> Document (shown "_id" (List.mem "_id" names) :: List.map (fun name -> shown name true) (List.filter (( <> ) "_id") names))

(* If the stages take one document after the other: what is found first, how it is read, and what is left to be done with it. *)
let in_parts (ask : Ask.t) e ?vars t =
  let first, rest = Aggregate.split (compile ask ?vars t) in
  let from () =
    let sort = match t.sort with Some natural when first.sort = Document [] -> natural | _ -> first.sort in
    Engine.cursor e ?hint:t.hint ?vars ~sort ~skip:first.skip ?limit:first.limit ~fields:(needed rest) ~scored:(Aggregate.scored rest) t.base first.selector
  in
  if Aggregate.goes_one_by_one rest then Some (first, from (), rest) else None

let cursor ask e ?vars t : Cursors.source =
  match in_parts ask e ?vars t with
  | Some (first, from, rest) when Aggregate.is_empty rest -> Cursors.found from ~limit:first.limit first.selector
  | Some (_, from, rest) -> Piped { from; through = rest; over = [] }
  | None -> Ready { rest = List.map Limits.encode_made (results ask e ?vars t) }

let at_a_time = 1000

let read ask e ?vars t () =
  match in_parts ask e ?vars t with
  | None -> List.to_seq (all ask e ?vars t) ()
  | Some (_, from, rest) ->
    let some () = Engine.next ?tx:(Ask.tx ask) ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) from at_a_time in
    let part () = if Engine.at_end from then None else Some (Aggregate.run rest (List.to_seq (some ())), ()) in
    Seq.concat_map List.to_seq (Seq.unfold part ()) ()
