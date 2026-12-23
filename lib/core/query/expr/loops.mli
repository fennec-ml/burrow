(** Something computed for each element of an array: [{$map: {input: [1, 2], in: {$multiply: ["$$this", 10]}}}] is [[10, 20]]. *)

val find : string -> (Term.call -> Term.t) option
(** The operator of this name, as ["$add"]. *)
