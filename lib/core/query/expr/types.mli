(** What type a value has, and how large it is: [{$type: 1.5}] is ["double"], [{$binarySize: "Köln"}] is 5. *)

val find : string -> (Term.call -> Term.t) option
(** The operator of this name, as ["$type"]. *)
