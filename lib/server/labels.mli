(** What an error lets a driver do by itself, as its [errorLabels]: send the write again, begin the transaction again. *)

val of_error : Bson.t -> int -> string list
(** For a command that was refused with this code. A command that is neither a numbered write nor in a transaction has none. *)

val of_write_concern : Bson.t -> int -> string list
(** For one that was done, though not as surely as was asked. *)
