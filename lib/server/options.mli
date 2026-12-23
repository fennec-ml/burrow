(** What every command can say. *)

val fields : (string * Fields.kind) list

val check : Bson.t -> unit
(** @raise Query.Refused.Refused for a version of the interface that is not known, or a read preference that is none *)

val time_limit : Bson.t -> float option
(** [maxTimeMS], in seconds. *)
