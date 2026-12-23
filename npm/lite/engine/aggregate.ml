(* The lite edition has no pipelines. *)

type t = unit
type find = Pipeline.find = { selector : Bson.t; sort : Bson.t; skip : int; limit : int option }

let none () = Lite.without "pipelines"
let compile ?vars:_ ?indexes:_ _ = none ()
let run ?most:_ ?pace:_ ?read:_ ?indexes:_ ?at_once:_ ?into:_ () _ = none ()
let documents ?vars:_ _ = none ()
let output () = none ()
let split () = none ()
let of_find ?sort:_ ?skip:_ ?limit:_ ?fields:_ _ = none ()
let scored () = none ()
let is_empty () = none ()
let is_near () = none ()
let fields () = none ()
let grouping () = none ()
let counted () = none ()
let goes_one_by_one () = none ()
let counting () = none ()
