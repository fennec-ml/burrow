type t = bytes (* what C knows of the way through both, which leads to pages only *)
type side = Burrow_lmdb.txn * Burrow_lmdb.dbi option

external open_ : was:side -> now:side -> t option = "burrow_between_open"
external found : t -> Raw.t list = "burrow_between_next"

let there (raw : Raw.t) = if raw.at = 0 then None else Some raw
let rec pairs = function was :: now :: rest -> (there was, there now) :: pairs rest | _ -> []
let next t = pairs (found t)
