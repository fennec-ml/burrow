(** The part of the interface that MongoDB promises not to change, its version 1. A client that says [apiStrict] wants to be told
    when it uses anything else. *)

val check : name:string -> Bson.t -> unit
(** @param name of the command, which has other names too
    @raise Query.Refused.Refused (323) for a command that is not in it, or a field or a stage *)
