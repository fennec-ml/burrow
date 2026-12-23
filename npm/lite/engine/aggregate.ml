(* The lite edition has no pipelines. *)

type t = unit
type read = string -> Bson.t -> Bson.t Seq.t
type head = { selector : Bson.t; sort : Bson.t; skip : int; limit : int option; rest : Bson.t list }

let compile ?vars:_ ?read:_ _ = Lite.without "pipelines"
let run () _ = Lite.without "pipelines"
let update ?vars:_ _ _ = Lite.without "pipelines"
let fields _ = None
let split _ = Lite.without "pipelines"
