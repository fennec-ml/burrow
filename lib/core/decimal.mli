(** Decimal128 as IEEE 754 defines it and MongoDB computes with it: 34 significant digits, half to even, and exponents that
    remember the zeros: 1.10 + 2 is 3.10.

    {[
      let price = Option.get (Decimal.of_string "19.90") in
      Decimal.(to_string (mul price (of_int64 3L))) = "59.70"
    ]} *)

type t = private
  | Finite of { neg : bool; digits : string; exp : int }  (** [digits] × 10^[exp]; no leading zeros *)
  | Infinity of { neg : bool }
  | Nan

val zero : t

val of_string : ?exact:bool -> string -> t option
(** Reads ["1.10"], ["-3E+5"], ["Infinity"], ["NaN"]. [None] also for a number too large or too small to be one, but digits
    past the 34th are dropped, as MongoDB does; with [exact] it is [None] then too. *)

val to_string : t -> string
(** The canonical form: ["1.10"] keeps its zero, and far exponents print as ["1E+40"]. *)

val of_int64 : int64 -> t

val of_float : ?digits:int -> float -> t
(** To 15 significant digits, zeros included, which is how MongoDB mixes a double into decimal arithmetic. *)

val to_float : t -> float

val to_int64 : t -> int64 option
(** Without what is after the point. [None] if it does not fit. *)

type mode := [ `Even | `Down | `Floor | `Ceil ]

val make : ?precision:int -> ?mode:mode -> neg:bool -> digits:string -> exp:int -> unit -> t
(** Rounded to as many digits as there is room for. *)

val compare : t -> t -> int
(** By value, so [1.10] equals [1.1]; NaN comes first. *)

val compare_float : t -> float -> int
(** The same with all the digits of the double, so [0.1] is less than the double [0.1]. *)

(** {2 Arithmetic}

    Rounded to 34 digits, or to those of [precision], half to even. *)

val add : ?precision:int -> t -> t -> t
val neg : t -> t
val mul : ?precision:int -> t -> t -> t
val div : ?precision:int -> t -> t -> t
val sqrt : ?precision:int -> t -> t

val rem : t -> t -> t
(** What is left of the first, with its sign: always exact. *)

val rescale : mode -> places:int -> t -> t
(** With [places] after the point, or as many as 34 digits leave room for; negative [places] round to tens and hundreds. *)

val whole : mode -> t -> t
(** Without a fraction, and NaN if that takes more than 34 digits. *)
