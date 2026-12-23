(** What a condition leaves of the values that a key can have. *)

(** The encoded values of one type, a part of them, or one alone. *)
type range = Point of string | Between of string * string option  (** up to and without the second, or to the end *)

type t = range list
(** In their order, and apart. *)

val of_condition : arrays:bool -> Query.Matcher.condition -> (t * bool) option
(** Where some value of every document is that meets the condition, and whether each document with one there does. [arrays]: a
    document can have several values. [None] if an index does not help, as for the size of an array. *)

val everything : t
val union : range list -> t
val intersect : t -> t -> t

val turned : t -> t
(** The same values in a key that goes down. *)

val points : t -> bool
val includes : t -> Bson.t -> bool
val is_within : t -> t -> bool

val lo : range -> string
val hi : range -> string option
