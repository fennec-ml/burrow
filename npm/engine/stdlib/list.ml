(* JavaScript sorts arrays, and as stable as OCaml its lists. *)
include Stdlib.List

let stable_sort compare l = Js.to_list (Js.meth (Js.of_list l) "sort" [| Js.any (fun a b : int -> compare a b) |])
let sort = stable_sort

(* of equal ones the first is kept *)
let[@tail_mod_cons] rec once compare = function
  | a :: b :: rest when compare a b = 0 -> once compare (a :: rest)
  | a :: rest -> a :: once compare rest
  | [] -> []

let sort_uniq compare l = once compare (sort compare l)
