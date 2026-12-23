(** [$convert] and its short forms: [{$toInt: "42"}] is 42, [{$convert: {input: "x", to: "int", onError: 0}}] is 0. *)

val find : string -> (Term.call -> Term.t) option
(** The operator of this name, as ["$toInt"]. *)
