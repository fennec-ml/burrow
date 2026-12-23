open Burrow
open Query

type place = Engine.t * Engine.collection

let collated collation = Vars.collated collation Vars.none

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
  | Remove { selector; multi } -> { Writes.nothing with removed = Engine.remove e ~tx ~multi ~vars c selector }

let write ((e, c) as place) ?tx ~ordered ?collation writes =
  let all tx = Writes.one_by_one ~ordered (one place ~vars:(collated collation) tx) writes in
  match tx with Some tx -> all tx | None -> Engine.together e ~alone:(Engine.collection_opt e (Engine.name c) = None) all

let find_and_modify (e, c) ?tx ~sort ~fields ?filters ?upsert ~after ?collation selector what =
  let project (q : Backend.query) =
    if q.fields = Bson.Document [] then Fun.id else Observer.(project (query ~vars:(Engine.vars e ?tx c (collated collation)) q))
  in
  (* a projection that is none is refused before anything is changed *)
  let shown = project (Backend.query ~selector ~fields ()) in
  let was, is, _ = Engine.find_and_modify e ?tx ~sort ?upsert ?filters ~vars:(collated collation) ~make_id:Ids.make c selector what in
  Option.map shown (if after then is else was)

let find_and_update place ?tx ~sort ~fields ~filters ~upsert ~after ?collation selector change =
  find_and_modify place ?tx ~sort ~fields ~filters ~upsert ~after ?collation selector (`Update change)

let find_and_remove place ?tx ~sort ~fields ?collation selector = find_and_modify place ?tx ~sort ~fields ~after:false ?collation selector `Remove

let rec parts cursor size f =
  f (Engine.next cursor size);
  if not (Engine.at_end cursor) then parts cursor size f

let iter (e, c) ~size (q : Backend.query) f =
  parts (Engine.cursor e ~vars:(collated q.collation) ~sort:q.sort ~skip:q.skip ~limit:q.limit ~fields:q.fields c q.selector) size (List.iter f)

let iter_aggregate (e, c) ~size ?collation stages f =
  let vars = Engine.vars e c (collated collation) in
  let first, rest = Aggregate.split (Aggregate.compile ~vars ~indexes:(Engine.indexes c) stages) in
  if Aggregate.goes_one_by_one rest then
    parts (Engine.cursor e ~vars ~sort:first.sort ~skip:first.skip ?limit:first.limit c first.selector) size (fun docs ->
        List.iter f (Aggregate.run rest (List.to_seq docs)))
  else List.iter f (Engine.aggregate e ~vars c stages)
