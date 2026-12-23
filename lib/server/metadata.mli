(** What a program says of itself when it comes, in the ["client"] of its first [hello]: the driver, the system and the name of the
    application. *)

val check : Bson.t option -> unit
(** @raise Query.Refused.Refused as MongoDB does, for what is not of the right form, and for what is too large to be kept for each
    connection *)
