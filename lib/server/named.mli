(** Tables of what has a name, which each command looks into several times. A usual one would compare the names as it compares
    anything. *)

include Hashtbl.S with type key = string

val of_list : (string * 'a) list -> 'a t
