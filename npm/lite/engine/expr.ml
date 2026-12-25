(* The lite edition computes nothing. *)

type t = unit

let at_one_time vars = vars
let compile ?vars:_ ?late:_ _ = Lite.without "expressions"
let term () = Lite.without "expressions"
let map _ _ () = ()
let unless_array () _ = ()
let constant () = None
let names () = None
let parts () = None
let reads () = None
let run () _ = Lite.without "expressions"
let paths _ = None
let fields _ = None
let missing = Fold.missing
let truthy : Bson.t -> bool = function Bool false | Null | Int 0 | Int64 0L | Float 0. -> false | v -> v != missing
