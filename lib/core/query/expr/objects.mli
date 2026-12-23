(** Fields by names that are values: [{$getField: {field: "a.b", input: "$o"}}] is what [o] has under the name ["a.b"], and
    [{$objectToArray: {a: 1}}] is [[{k: "a", v: 1}]]. *)

val find : string -> (Term.call -> Term.t) option
(** The operator of this name, as ["$getField"]. *)
