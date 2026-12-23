(** Numbers: sums, products, rounding, powers, logarithms, angles and bits.

    [{$add: [1, 0.5]}] is 1.5, [{$round: [2.675, 2]}] is 2.67, for the double is a little less than that, and [{$bitAnd: [6, 3]}]
    is 2. Which type a result has is decided in {!Num}. *)

val find : string -> (Term.call -> Term.t) option
(** The operator of this name, as ["$add"]. *)
