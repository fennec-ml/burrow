(** Tables of what has a name, which each command looks into several times. A usual one would compare the names as it compares
    anything. *)

include Hashtbl.S with type key = string

val of_list : (string * 'a) list -> 'a t

val among : string list -> string -> bool
(** Given the names it makes a table of them, for there can be very many, and as many can be asked for. *)
