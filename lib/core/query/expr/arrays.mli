(** Elements by their place, arrays put together, cut, counted and sorted: [{$slice: [[1, 2, 3], -2]}] is [[2, 3]],
    [{$zip: {inputs: [[1, 2], ["a", "b"]]}}] is [[[1, "a"], [2, "b"]]]. *)

val find : string -> (Term.call -> Term.t) option
(** The operator of this name, as ["$slice"]. *)
