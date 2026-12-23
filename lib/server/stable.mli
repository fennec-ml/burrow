(** The part of the interface that MongoDB promises not to change, its version 1. A client that says [apiStrict] wants to be told
    when it uses anything else. *)

val check : needed:bool -> name:string -> Bson.t -> unit
(** @param needed a command has to say its version, which is the server's parameter [requireApiVersion]
    @param name of the command, which has other names too
    @raise Query.Refused.Refused for a version that is not known, and with [apiStrict] (323) for a command that is not in it, or a field,
    a stage or an expression *)

val is_strict : Bson.t -> bool

val check_inside : name:string -> Bson.t -> unit
(** Only the stages and expressions, which is what counts of a command that is explained for one that {!is_strict}. *)

val asked : Bson.t -> Bson.t
(** What a command says of it: [{apiVersion: "1", apiStrict: true}]. *)

val check_same : Bson.t -> by:string -> Bson.t -> unit
(** What belongs together has to say the same: [check_same cmd ~by:"the cursor-creating command" before], which is what that [asked].
    @raise Query.Refused.Refused (347) *)
