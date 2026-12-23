(** What a driver asks first, and what the only member of a replica set says of itself. *)

val fields : (string * Fields.kind) list
val run : Ask.t -> Answer.t

val times : Server.t -> Burrow.Clock.time -> Answer.t
(** What a member of a replica set adds to every answer, with the time that it is of. Nothing without one. *)
