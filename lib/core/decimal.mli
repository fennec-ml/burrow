(** Decimal128 arithmetic: 34 significant digits, half to even, as MongoDB computes. *)

type t = private
  | Finite of { neg : bool; digits : string; exp : int }  (** [digits] × 10^[exp]; no leading zeros *)
  | Infinity of { neg : bool }
  | Nan

val zero : t

val of_string : string -> t option
(** Reads ["1.10"], ["-3E+5"], ["Infinity"], ["NaN"]. *)

val to_string : t -> string
(** The canonical form: ["1.10"] keeps its zero, and far exponents print as ["1E+40"]. *)

val of_int64 : int64 -> t

val of_float : ?digits:int -> float -> t
(** To 15 significant digits if not told otherwise, which is how MongoDB mixes a double into decimal arithmetic. *)

val to_float : t -> float

val to_int64 : t -> int64 option
(** The whole number it is, if it is one and fits. *)

val make : neg:bool -> digits:string -> exp:int -> t
(** Rounds to 34 digits. *)

val compare : t -> t -> int
(** By value, so [1.10] equals [1.1]; NaN comes first. *)

val compare_float : t -> float -> int
(** The same with all the digits of the double, so [0.1] is less than the double [0.1]. *)

val add : t -> t -> t
val neg : t -> t
val mul : t -> t -> t
val div : t -> t -> t

val rem : t -> t -> t
(** What is left of the first after taking away the second as often as it fits, exactly. It has the sign of the first. *)

val round : [ `Even | `Down | `Floor | `Ceil ] -> places:int -> t -> t
(** To [places] after the point; negative [places] round to tens and hundreds. *)
