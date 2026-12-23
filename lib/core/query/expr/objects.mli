(** Fields by names that are values: [{$getField: {field: "a.b", input: "$o"}}] is what [o] has under the name ["a.b"], and
    [{$objectToArray: {a: 1}}] is [[{k: "a", v: 1}]]. *)

val find : string -> (Term.call -> Term.t) option
(** The operator of this name, as ["$getField"]. *)

val last_of_each : (string * 'a) list -> (string * 'a) list
(** Where a name comes more than once, its last value in the place of the first. *)
