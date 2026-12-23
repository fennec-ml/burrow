(* OCaml's own has an exception and tells how to print it, for which all of printf comes along. *)

external id : 'a -> 'a = "%identity"

let const c _ = c
let negate p x = not (p x)
