(** What all connections are doing at this moment, and ending some of it. *)

val in_progress : Ask.t -> Bson.t list
(** For [$currentOp]. Who may not write in [admin] sees his own only. *)

val current : Ask.t -> Answer.t
(** [currentOp] *)

val kill_fields : (string * Fields.kind) list

val kill : Ask.t -> Answer.t
(** [killOp] *)
