(** What an error lets a driver do by itself, as its [errorLabels]: send the write again, begin the transaction again, go on with the
    change stream from where it was, wait longer than usual. *)

val of_error : Bson.t -> int -> string list
(** For a command that was refused with this code. One that is neither a numbered write nor in a transaction, and begins no change
    stream, has hardly any. *)

val of_stream : int -> string list
(** For a change stream that was to go on. *)

val of_write_concern : Bson.t -> int -> string list
(** For one that was done, though not as surely as was asked. *)
