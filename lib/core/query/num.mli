(** Arithmetic between the kinds of number, with MongoDB's rule for the kind of the result: the wider of the two. An int that
    outgrows 32 bits is a long, and a long that outgrows 64 a double.

    {[
      Query.Num.plus (Int 2147483647) (Int 1) = Int64 2147483648L && Query.Num.times (Int 2) (Float 1.5) = Float 3.
    ]} *)

val is_number : Bson.t -> bool
val is_nan : Bson.t -> bool

val is_whole : Bson.t -> bool
(** Whether it is an int or a long; a double without a fraction is not. *)

(** {2 Computing}

    Both must be numbers. *)

val plus : Bson.t -> Bson.t -> Bson.t
val minus : Bson.t -> Bson.t -> Bson.t
val times : Bson.t -> Bson.t -> Bson.t

val over : Bson.t -> Bson.t -> Bson.t
(** The quotient, a double or a decimal. *)

val rem : Bson.t -> Bson.t -> Bson.t
(** The second must not be zero. *)

val add : Bson.t -> Bson.t -> Bson.t option
(** {!plus}, but [None] when a long overflows. *)

val mul : Bson.t -> Bson.t -> Bson.t option

(** {2 From one kind to another} *)

val of_int64 : int64 -> Bson.t
(** An int if it fits, else a long. *)

val long : Bson.t -> int64
(** Of an int or a long. *)

val to_int64 : Bson.t -> int64 option
(** The whole number the value is, if it is one and fits. *)

val to_int32 : Bson.t -> int option
(** The same for 32 bits. *)

val to_long : Bson.t -> int64 option
(** As MongoDB makes a long of a number for its own use: a double loses its fraction, a decimal is rounded. [None] if it does
    not fit. *)

val clamp : int64 -> int
(** As an [int], or the nearest there is: it holds less than an [int64], above all in JavaScript. *)

val whole : Bson.t -> int option
(** Any number, cut to a whole one and then to the nearest [int] there is, as [Float 1e300] to [max_int]. NaN is 0, for MongoDB
    has it so. *)

val nearest_int32 : Bson.t -> int option
(** Any number as {!to_long} has it, or the nearest that has 32 bits. NaN is 0. *)

val sum : int -> int -> int
(** Of two that are not negative; [max_int] if it is more than that. *)

val exactly : string -> Bson.t -> int64
(** For the field of this name, where MongoDB takes nothing but a whole number.
    @raise Refused.Refused which says what is wrong with it *)

val to_float : Bson.t -> float
(** NaN for what is no number. *)

val to_decimal : Bson.t -> Decimal.t
(** As operands are widened: a double to 15 digits. *)

val of_decimal : Decimal.t -> Bson.t
