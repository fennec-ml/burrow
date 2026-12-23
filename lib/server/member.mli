(** What the only member of a replica set answers about the set: the [replSet…] commands. Without a set they are refused, as by
    a mongod that was not begun with [--replSet]. *)

val me : Ask.t -> Replica_set.t -> Bson.t

val state : Ask.t -> (string * Bson.t) list
val status : Ask.t -> Answer.t
val config : Ask.t -> Answer.t
val initiate : Ask.t -> Answer.t
val configure : Ask.t -> Answer.t

val resume : Server.t -> unit
(** Finds what was written down in an earlier life. *)

val show_defaults : Ask.t -> Answer.t
val default_fields : (string * Fields.kind) list
val set_defaults : Ask.t -> Answer.t
(** What counts for who says nothing, see {!Defaults}. *)

val resize_fields : (string * Fields.kind) list
val resize_log : Ask.t -> Answer.t
(** How far the log of all databases goes back, see {!Burrow.Oplog.resized}. *)

val step_down_fields : (string * Fields.kind) list
val step_down : Ask.t -> Answer.t
val rollback_id : Ask.t -> Answer.t

val as_primary : string -> Ask.t -> Answer.t
(** Refuses what only another member could do, with this text. *)
