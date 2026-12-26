(* Nobody else is running. *)

type t = unit

let create () = ()
let protect () f = f ()
