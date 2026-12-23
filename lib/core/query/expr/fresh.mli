(** What is new each time: [{$rand: {}}], [{$createObjectId: {}}], [{$createUUID: {}}]. *)

val find : string -> (Term.call -> Term.t) option
(** The operator of this name, as ["$rand"]. *)
