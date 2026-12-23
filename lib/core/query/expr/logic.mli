(** What is true, what is chosen by it, and names for values: [{$cond: [{$gte: ["$age", 18]}, "adult", "child"]}],
    [{$let: {vars: {net: "$price"}, in: {$multiply: ["$$net", 1.19]}}}]. Whatever a constant decides is left out when the expression
    is read. *)

val find : string -> (Term.call -> Term.t) option
(** The operator of this name, as ["$cond"]. *)
