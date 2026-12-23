(** What a driver asks first, and what the only member of a replica set says of itself. *)

val fields : (string * Fields.kind) list
val run : Ask.t -> Answer.t

val times : Server.t -> Answer.t
(** What a member of a replica set adds to every answer. Nothing without one. *)

(** {1 [replSet…]} *)

val status : Ask.t -> Answer.t
val config : Ask.t -> Answer.t
val initiate : Ask.t -> Answer.t
val step_down : Ask.t -> Answer.t
val rollback_id : Ask.t -> Answer.t
