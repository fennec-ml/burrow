type collection = Minimongo.t

let insert = Minimongo.insert
let insert_many c docs = List.map (insert c) docs
let update c ?multi ?upsert ?filters ?collation selector change = Minimongo.update c ?multi ?upsert ?filters ?collation selector change
let remove = Minimongo.remove

let changed pairs : Backend.written =
  let count f = List.length (List.filter f pairs) in
  { Writes.nothing with
    matched = count (fun (before, _) -> Option.is_some before);
    modified = count (function Some before, after -> before != after | None, _ -> false);
    upserted = List.filter_map (function None, doc -> Option.map (fun id -> (0, id)) (Bson.get doc "_id") | Some _, _ -> None) pairs }

let one ?collation c : Backend.write -> Backend.written =
  let first ?(multi = false) selector = Backend.query ~selector ~limit:(if multi then 0 else 1) ?collation () in
  function
  | Insert d -> ignore (insert c d); { Writes.nothing with inserted = 1 }
  | Update { selector; change; multi; upsert; filters } -> changed (Minimongo.modify c ~upsert ~filters (first ~multi selector) change)
  | Replace { selector; document; upsert } -> changed (Minimongo.modify c ~upsert (first selector) document)
  | Remove { selector; multi } -> { Writes.nothing with removed = List.length (Minimongo.take c (first ~multi selector)) }

let write ?(ordered = true) ?collation c writes =
  List.iter Writes.check writes;
  Writes.(settle ~ordered (one_by_one ~ordered (one ?collation c) writes))

(* a projection that is none is refused before anything is changed *)
let one_found ?sort ?fields ?(after = false) ?collation c selector f =
  let q = Backend.query ~selector ?sort ?fields ~limit:1 ?collation () in
  let show = Observer.project_changed ~after Minimongo.(query (of_query c q)) in
  Option.map show (f q)

let find_and_update ?sort ?fields ?filters ?upsert ?(after = false) ?collation c selector change =
  one_found ?sort ?fields ~after ?collation c selector (fun q ->
      match Minimongo.modify c ?upsert ?filters q change with (before, now) :: _ -> if after then Some now else before | [] -> None)

let find_and_remove ?sort ?fields ?collation c selector = one_found ?sort ?fields ?collation c selector (fun q -> List.nth_opt (Minimongo.take c q) 0)
let find c q = Minimongo.(fetch (of_query c q))
let find_one c q = Minimongo.(first (of_query c q))
let iter ?size:_ c q f = List.iter f (find c q)
let count ?collation c selector = Minimongo.(count (find c ~selector ?collation ()))
let estimated_count c = count c (Document [])
let aggregate ?collation c stages = Minimongo.aggregate ?collation c stages
let iter_aggregate ?size:_ ?collation c stages f = List.iter f (aggregate ?collation c stages)
let distinct ?collation c key selector = Minimongo.distinct c ~key ~selector ?collation ()

let handle (h : Minimongo.handle) = { Backend.stop = h.stop }
let observe_changes c q ~added ~changed ~removed = handle Minimongo.(observe_changes (of_query c q) ~added ~changed ~removed ())
let observe c q ~added ~changed ~removed = handle Minimongo.(observe (of_query c q) ~added ~changed ~removed ())

let observe_count ?collation c selector tell = handle (Minimongo.observe_count c ?collation selector tell)

let watch c f =
  let tell (change : Minimongo.change) =
    match (change.old_doc, change.new_doc) with
    | None, Some d -> f (Backend.Inserted d)
    | Some _, Some d -> f (Updated d)
    | Some d, None -> Option.iter (fun id -> f (Backend.Removed id)) (Bson.get d "_id")
    | None, None -> ()
  in
  { Backend.stop = (Minimongo.watch c tell).stop }

let fence = Minimongo.on_drained
let ensure_index = Minimongo.ensure_index
let drop_index = Minimongo.drop_index
let index_names = Minimongo.index_names
let ensure_collation = Minimongo.ensure_collation
let ensure_validator = Minimongo.set_validator
