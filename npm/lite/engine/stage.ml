(* The lite edition has no pipelines, and so none that update. *)

type how = Fields of Projection.t | Root of Expr.t | With_score of how
type change = { how : how; fate : string -> Projection.fate; reads : string list option }

type unwinding = { at : string; keeps : bool; index : string option }

let none () = Lite.without "pipelines"
let apply _ = none ()
let of_spec _ = none ()
let most = 0
let check_length _ = none ()
let change ?vars:_ ?late:_ _ _ = none ()
let update ?vars:_ _ = none ()
let unwind _ = none ()
let redact ?vars:_ _ = none ()
let count _ = none ()
let sort ?vars:_ _ = none ()
let sample _ = none ()
