(** What all connections are doing at this moment, and ending some of it. *)

val in_progress : Ask.t -> all:bool -> idle:bool -> Bson.t list
(** For [$currentOp].
    @param all those of others too
    @param idle connections as well that are doing nothing *)

val current : Ask.t -> Answer.t
(** [currentOp] *)

val kill_fields : (string * Fields.kind) list

val is_own : Ask.t -> bool
(** Whether [killOp] names something that who asks has begun. *)

val kill : Ask.t -> Answer.t
(** [killOp] *)
