(** What every command can say. *)

val fields : (string * Fields.kind) list

val check : Bson.t -> unit
(** @raise Query.Refused.Refused for a read preference that is none, or a time of the set that nobody can have *)

val time : Bson.t -> float option
(** [maxTimeMS], in seconds.
    @raise Query.Refused.Refused if that is none *)

val time_limit : Bson.t -> float option
(** The same, where 0 is as good as nothing. *)
