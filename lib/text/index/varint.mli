(** Whole numbers from zero on, small ones in few bytes: seven bits in each, the lowest first. *)

val last_shift : int
(** Of the last seven bits that a number can have. *)

val add : Buffer.t -> int -> unit
val add_string : Buffer.t -> string -> unit
(** Its length, and itself. *)

type reader = { text : string; mutable at : int }

val read : reader -> int
(** @raise Codec.Malformed at the end, as {!read_string} *)

val read_string : reader -> string

val malformed : unit -> 'a
(** @raise Codec.Malformed in any case: something is not there, or not what it can be. Whatever a disk has made of an index, this is all that comes of it. *)
