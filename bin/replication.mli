(** What the log says of a replica set. *)

val none : Log.t -> unit
(** It is still to be begun. *)

val in_use : Log.t -> context:string -> first:bool -> Bson.t -> unit
(** This is its configuration from now on.
    @param first it had none before *)
