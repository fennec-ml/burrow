(* See fusion.ml. *)

type t = |

let without name = Refused.refuse 224 "there is no %s in this package, but a server of Burrow has it" name
let read ?vars:_ ?late:_ _ = without "$score"
let flow (t : t) = match t with _ -> .
let is_of_each (t : t) = match t with _ -> .
let each (t : t) _ = match t with _ -> .
