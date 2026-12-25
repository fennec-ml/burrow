(** What all connections are doing at this moment, what they have left open, and ending some of it. *)

val in_progress : Ask.t -> all:bool -> connections:bool -> sessions:bool -> cursors:bool -> Bson.t list
(** For [$currentOp].
    @param all those of others too
    @param connections that are doing nothing as well
    @param sessions whose transaction is open while their client does something else
    @param cursors that wait to be asked for more *)

val current : Ask.t -> Answer.t
(** [currentOp] *)

val is_own : Ask.t -> bool
(** Whether [killOp] names something that who asks has begun. *)

val kill : Ask.t -> Answer.t
(** [killOp] *)
