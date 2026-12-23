(** What a driver asks first, and what the only member of a replica set says of itself. *)

val fields : (string * Fields.kind) list
val run : Ask.t -> Answer.t

val of_member : Ask.t -> Replica_set.t -> primary:string * Bson.t -> (string * Bson.t) list
(** What the only member of a set says of itself and of the set.
    @param primary the field that says that it can be written to, which has had several names *)

val times : Server.t -> Burrow.Clock.time -> Answer.t
(** What a member of a replica set adds to every answer, with the time that it is of. Nothing without one. *)
