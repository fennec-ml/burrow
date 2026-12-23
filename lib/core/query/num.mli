(** Arithmetic between the kinds of number, with MongoDB's rules for the kind of the result: the wider of the two, and an int
    that outgrows 32 bits is a long. *)

val is_number : Bson.t -> bool

val add : Bson.t -> Bson.t -> Bson.t option
val sub : Bson.t -> Bson.t -> Bson.t option

val mul : Bson.t -> Bson.t -> Bson.t option
(** [None] when a long overflows. *)

val of_int64 : int64 -> Bson.t
(** An int if it fits, else a long. *)

val to_int64 : Bson.t -> int64 option
(** The whole number the value is, if it is one and fits. *)

val float_to_string : float -> string
(** As few digits as read back to the same number. *)

val to_long : Bson.t -> int64 option
(** As MongoDB makes a long of a number for its own use: a double loses its fraction, a decimal is rounded. [None] if it does
    not fit. *)
