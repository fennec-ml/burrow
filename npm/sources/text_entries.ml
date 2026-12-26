(* Text indexes are a library of their own, which a page does not have: so there are none. *)

type t = |

let none _ = None
let moved _ (t : t) ~at:_ ~before:_ ~after:_ = match t with _ -> .
let enter _ (t : t) _ = match t with _ -> .
let answers (t : t) _ _ ~scored:_ = match t with _ -> .
