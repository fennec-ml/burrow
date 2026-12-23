(** Whole numbers from zero on, small ones in few bytes: seven bits in each, the lowest first. *)

val add : Buffer.t -> int -> unit
val add_string : Buffer.t -> string -> unit
(** Its length, and itself. *)

type reader = { text : string; mutable at : int }

val read : reader -> int
val read_string : reader -> string
