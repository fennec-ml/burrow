(* The lite edition has no pipelines, and so none that update. *)

type change = { apply : Bson.t -> Bson.t; keeps : string -> bool; reads : string list option; copied : Projection.copied option }

let none () = Lite.without "pipelines"
let of_spec _ = none ()
let check_length _ = none ()
let change ?vars:_ ?late:_ _ _ = none ()
let update ?vars:_ _ = none ()
let unwind _ = none ()
let redact ?vars:_ ?asked:_ _ = none ()
let count _ = none ()
let sort ?vars:_ _ = none ()
let sample _ = none ()
