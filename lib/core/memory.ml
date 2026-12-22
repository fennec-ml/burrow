type collection = Minimongo.t

let insert = Minimongo.insert
let update c ~multi ~upsert ?filters selector change = Minimongo.update c ~multi ~upsert ?filters selector change
let remove = Minimongo.remove
let find c q = Minimongo.(fetch (of_query c q))
let find_one c q = Minimongo.(first (of_query c q))
let iter ?size:_ c q f = List.iter f (find c q)
let count c selector = Minimongo.(count (find c ~selector ()))
let aggregate c stages = Minimongo.aggregate c stages
let distinct c key selector = Minimongo.distinct c ~key ~selector ()

let observe_changes c q ~added ~changed ~removed =
  let h = Minimongo.(observe_changes (of_query c q)) ~added ~changed ~removed () in
  { Backend.stop = h.stop }

let fence = Minimongo.on_drained
let ensure_index = Minimongo.ensure_index
let drop_index = Minimongo.drop_index
let index_names = Minimongo.index_names
let ensure_validator = Minimongo.set_validator
