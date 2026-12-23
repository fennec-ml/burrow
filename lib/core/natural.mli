(** Whole numbers from zero, of any size: what {!Decimal} computes with.

    {[
      let quotient, rest = Natural.(div (of_string "10000000000000000000000") (of_int 7)) in
      Natural.to_string quotient = "1428571428571428571428" && Natural.to_string rest = "4"
    ]} *)

type t

val zero : t
val is_zero : t -> bool
val of_int : int -> t
val of_string : string -> t

val to_string : t -> string
(** Without zeros in front. *)

val compare : t -> t -> int
val add : t -> t -> t

val sub : t -> t -> t
(** The second must not be the larger. *)

val mul : t -> t -> t

val div : t -> t -> t * t
(** The quotient and the rest. *)

val sqrt : t -> t
(** Rounded down. *)
