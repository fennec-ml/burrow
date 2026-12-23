(** Arrays as sets, where neither order nor repetition counts: [{$setUnion: [[2, 1], [1, 3]]}] is [[1, 2, 3]]. *)

val find : string -> (Term.call -> Term.t) option
(** The operator of this name, as ["$setUnion"]. *)
