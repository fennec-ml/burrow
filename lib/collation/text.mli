(** From a text to its collation elements. *)

val elements : Order.t -> normal:bool -> numbers:bool -> string -> Elements.t
(** [normal] takes marks that follow each other in any order, else they are taken as they come. [numbers] are sorted by their value. *)

val characters : Order.t -> string -> int array * int
(** The characters without composed ones, in an array of which so many are used. *)

val put_marks_in_order : Order.t -> int array -> int -> unit
(** So that two texts that look the same are the same: with this, {!characters} is Unicode's normalization form D. *)
