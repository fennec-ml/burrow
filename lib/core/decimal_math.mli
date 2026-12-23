(** The functions of a Decimal128 that have no exact result, right to the last of its 34 digits.

    {[
      Decimal.to_string (Decimal_math.exp (Decimal.of_int64 1L)) = "2.718281828459045235360287471352662"
    ]}

    Outside of a function's bounds the result means nothing. *)

val exp : Decimal.t -> Decimal.t
val ln : Decimal.t -> Decimal.t
val log10 : Decimal.t -> Decimal.t
val pow : Decimal.t -> Decimal.t -> Decimal.t

val sigmoid : Decimal.t -> Decimal.t
(** 1 / (1 + e⁻ˣ). *)

val sin : Decimal.t -> Decimal.t
val cos : Decimal.t -> Decimal.t
val tan : Decimal.t -> Decimal.t
val asin : Decimal.t -> Decimal.t
val acos : Decimal.t -> Decimal.t
val atan : Decimal.t -> Decimal.t

val atan2 : Decimal.t -> Decimal.t -> Decimal.t
(** [atan2 y x]. *)

val sinh : Decimal.t -> Decimal.t
val cosh : Decimal.t -> Decimal.t
val tanh : Decimal.t -> Decimal.t
val asinh : Decimal.t -> Decimal.t
val acosh : Decimal.t -> Decimal.t
val atanh : Decimal.t -> Decimal.t
