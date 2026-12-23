type t = nativeint

external open_ : was:Burrow_lmdb.txn -> now:Burrow_lmdb.txn -> Burrow_lmdb.dbi -> t option = "burrow_between_open"
external found : t -> Raw.t list = "burrow_between_next"
external close : t -> unit = "burrow_between_close" [@@noalloc]

let there (raw : Raw.t) = if raw.at = 0 then None else Some raw
let rec pairs = function was :: now :: rest -> (there was, there now) :: pairs rest | _ -> []
let next t = pairs (found t)
