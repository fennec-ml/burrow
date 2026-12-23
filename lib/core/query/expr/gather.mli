(** The accumulators of [$group] over the values that one document has: [{$sum: "$items.price"}], [{$max: ["$a", "$b"]}],
    [{$maxN: {input: [3, 1, 2], n: 2}}], which is [[3, 2]]. *)

val find : string -> (Term.call -> Term.t) option
(** The operator of this name, as ["$add"]. *)
