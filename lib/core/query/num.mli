(** Arithmetic between the kinds of number, with MongoDB's rules for the kind of the result: the wider of the two, and an int
    that outgrows 32 bits is a long. *)

val is_number : Bson.t -> bool
val is_nan : Bson.t -> bool

val add : Bson.t -> Bson.t -> Bson.t option
val sub : Bson.t -> Bson.t -> Bson.t option

val mul : Bson.t -> Bson.t -> Bson.t option
(** [None] when a long overflows. *)

val plus : Bson.t -> Bson.t -> Bson.t
val minus : Bson.t -> Bson.t -> Bson.t

val times : Bson.t -> Bson.t -> Bson.t
(** The same three, of two numbers: when a long overflows it is a double. *)

val over : Bson.t -> Bson.t -> Bson.t
(** The quotient, a double or a decimal. *)

val of_int64 : int64 -> Bson.t
(** An int if it fits, else a long. *)

val to_int64 : Bson.t -> int64 option
(** The whole number the value is, if it is one and fits. *)

val to_decimal : Bson.t -> Decimal.t
(** Of a double its first 15 digits. *)

val of_decimal : Decimal.t -> Bson.t

val float_to_string : float -> string
(** As few digits as read back to the same number. *)

val to_long : Bson.t -> int64 option
(** As MongoDB makes a long of a number for its own use: a double loses its fraction, a decimal is rounded. [None] if it does
    not fit. *)

val clamp : int64 -> int
(** As an [int], or the nearest there is: it holds less than an [int64], above all in JavaScript. *)
