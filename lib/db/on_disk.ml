open Burrow
open Query

type place = Engine.t * Engine.collection

let turn = 0.002

let pace = function
  | Some _ -> None
  | None ->
    let since = ref 0. in
    (* it begins with the first look at the clock, which a short call never comes to *)
    let step () =
      if Unix.gettimeofday () -. !since > turn then begin
        if !since > 0. && Tx.scheduled () then Eio.Fiber.yield ();
        since := Unix.gettimeofday ()
      end
    in
    Some step

let one (e, c) tx : Backend.write -> Backend.written =
  (* one that has changed some documents when it is refused leaves them as they were *)
  let whole ~multi f = if multi then Engine.part tx f else f tx in
  let update ?(multi = false) ?filters ~upsert selector change =
    let r = whole ~multi (fun tx -> Engine.update e ~tx c ~multi ~upsert ?filters ~make_id:Ids.make selector change) in
    { Writes.nothing with matched = r.matched; modified = r.modified; upserted = List.map (fun id -> (0, id)) (Option.to_list r.upserted) }
  in
  function
  | Insert d -> ignore (Engine.insert e ~tx c d); { Writes.nothing with inserted = 1 }
  | Update { selector; change; multi; upsert; filters } -> update ~multi ~filters ~upsert selector change
  | Replace { selector; document; upsert } -> update ~upsert selector document
  | Remove { selector; multi } -> { Writes.nothing with removed = Engine.remove e ~tx ~multi c selector }

let write ((e, c) as place) ?tx ~ordered writes =
  let step = Option.value ~default:ignore (pace tx) in
  let all tx = Writes.one_by_one ~ordered (fun write -> step (); one place tx write) writes in
  match tx with Some tx -> all tx | None -> Engine.together e ~alone:(Engine.collection_opt e (Engine.name c) = None) all

let find_and_modify (e, c) ?tx ~sort ~fields ?filters ?upsert ~after selector what =
  (* a projection that is none is refused before anything is changed *)
  let show = Observer.(project_changed ~after (query (Backend.query ~selector ~fields ()))) in
  let was, is, _ = Engine.find_and_modify e ?tx ?pace:(pace tx) ~sort ?upsert ?filters ~make_id:Ids.make c selector what in
  Option.map show (if after then is else was)

let find_and_update place ?tx ~sort ~fields ~filters ~upsert ~after selector change =
  find_and_modify place ?tx ~sort ~fields ~filters ~upsert ~after selector (`Update change)

let find_and_remove place ?tx ~sort ~fields selector = find_and_modify place ?tx ~sort ~fields ~after:false selector `Remove

let parts cursor size f =
  let pace = pace None in
  let rec go () =
    f (Engine.next ?pace cursor size);
    if not (Engine.at_end cursor) then go ()
  in
  go ()

let iter (e, c) ~size (q : Backend.query) f =
  parts (Engine.cursor e ~sort:q.sort ~skip:q.skip ~limit:q.limit ~fields:q.fields c q.selector) size (List.iter f)

let iter_aggregate (e, c) ~size stages f =
  let first, rest = Aggregate.split (Aggregate.compile ~indexes:(Engine.indexes c) stages) in
  if Aggregate.goes_one_by_one rest then
    parts (Engine.cursor e ~sort:first.sort ~skip:first.skip ?limit:first.limit c first.selector) size (fun docs ->
        List.iter f (Aggregate.run rest (List.to_seq docs)))
  else List.iter f (Engine.aggregate e ?pace:(pace None) c stages)
