(* The lite edition computes nothing. *)

type t = unit
type vars = (string * Bson.t ref) list

let compile ?vars:_ _ = Lite.without "expressions"
let run () _ = Lite.without "expressions"
let fields _ = None
let missing = Fold.missing
let truthy : Bson.t -> bool = function Bool false | Null | Int 0 | Int64 0L | Float 0. -> false | v -> v != missing
let convert _ _ = Lite.without "conversions"
