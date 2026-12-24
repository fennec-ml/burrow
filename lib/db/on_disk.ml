open Burrow
open Query

type place = Engine.t * Engine.collection

let with_vars collation f =
  let shared = Script.share () in
  match f Vars.(scripted ~scripts:(Script.make ~shared ()) (collated collation none)) with
  | v -> Script.rest shared; v
  | exception e -> Script.rest shared; raise e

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

let one (e, c) ~vars tx : Backend.write -> Backend.written =
  (* one that has changed some documents when it is refused leaves them as they were *)
  let whole ~multi f = if multi then Engine.part tx f else f tx in
  let update ?(multi = false) ?filters ~upsert selector change =
    let r = whole ~multi (fun tx -> Engine.update e ~tx c ~multi ~upsert ?filters ~vars ~make_id:Ids.make selector change) in
    { Writes.nothing with matched = r.matched; modified = r.modified; upserted = List.map (fun id -> (0, id)) (Option.to_list r.upserted) }
  in
  function
  | Insert d -> ignore (Engine.insert e ~tx c d); { Writes.nothing with inserted = 1 }
  | Update { selector; change; multi; upsert; filters } -> update ~multi ~filters ~upsert selector change
  | Replace { selector; document; upsert } -> update ~upsert selector document
  | Remove { selector; multi } -> { Writes.nothing with removed = whole ~multi (fun tx -> Engine.remove e ~tx ~multi ~vars c selector) }

let write ((e, c) as place) ?tx ~ordered ?collation writes =
  let step = Option.value ~default:ignore (pace tx) in
  with_vars collation @@ fun vars ->
  let one = one place ~vars in
  let all tx = Writes.one_by_one ~ordered (fun write -> step (); one tx write) writes in
  match tx with Some tx -> all tx | None -> Engine.together e ~alone:(Engine.collection_opt e (Engine.name c) = None) all

let find_and_modify (e, c) ?tx ~sort ~fields ?filters ?upsert ~after ?collation selector what =
  with_vars collation @@ fun vars ->
  (* a projection that is none is refused before anything is changed *)
  let show =
    if fields = Bson.Document [] && not (Scored.is_asked sort) then Fun.id
    else Observer.(project_changed ~after (query ~vars:{ (Engine.vars e ?tx c vars) with meta = Scored.lost } (Backend.query ~selector ~sort ~fields ())))
  in
  let was, is, _ = Engine.find_and_modify e ?tx ?pace:(pace tx) ~sort ~fields ?upsert ?filters ~vars ~make_id:Ids.make c selector what in
  Option.map show (if after then is else was)

let find_and_update place ?tx ~sort ~fields ~filters ~upsert ~after ?collation selector change =
  find_and_modify place ?tx ~sort ~fields ~filters ~upsert ~after ?collation selector (`Update change)

let find_and_remove place ?tx ~sort ~fields ?collation selector = find_and_modify place ?tx ~sort ~fields ~after:false ?collation selector `Remove

let parts ?tx cursor size f =
  let pace = pace tx in
  let rec go () =
    f (Engine.next ?tx ?pace cursor size);
    if not (Engine.at_end cursor) then go ()
  in
  go ()

let iter (e, c) ?tx ~size (q : Backend.query) f =
  with_vars q.collation @@ fun vars ->
  parts ?tx (Engine.cursor e ?tx ~vars ~sort:q.sort ~skip:q.skip ~limit:q.limit ~fields:q.fields c q.selector) size (List.iter f)

let iter_aggregate (e, c) ?tx ~size ?collation stages f =
  with_vars collation @@ fun vars ->
  let vars = Engine.vars e ?tx c vars in
  let pipeline = Aggregate.compile ~vars ~indexes:(Engine.indexes ?tx c) ~from:(Engine.name c) stages in
  let first, rest = Aggregate.split pipeline in
  (* what is near is only looked for in a collection that is there *)
  let is_refused = Aggregate.is_near pipeline && Engine.collection_opt e ?tx (Engine.name c) = None in
  if Aggregate.goes_one_by_one rest && not is_refused then
    let from = Engine.cursor e ?tx ~vars ~sort:first.sort ~skip:first.skip ?limit:first.limit ~through:rest c first.selector in
    parts ?tx from size (fun docs -> List.iter f (Aggregate.run rest (List.to_seq docs)))
  else List.iter f (Engine.aggregate e ?tx ?pace:(pace tx) ~vars c stages)
