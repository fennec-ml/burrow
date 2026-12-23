(** [readConcern] and [writeConcern]: how sure a client wants to be of what it reads and writes.

    With one server they come down to one question, which is whether the disk has it. *)

val check_read : Server.t -> Bson.t -> name:string -> reads:bool -> in_transaction:bool -> unit
(** @param reads whether it is one of the commands that can have any level *)

val of_write : Server.t -> Bson.t -> Write_concern.t option
(** What the command says, or else what counts for all.
    @raise Query.Refused.Refused before anything is written, for what this server can never do *)

val satisfy : Write_concern.t -> Server.t -> string list -> Answer.t
(** After a write to these databases, or to any if the list is empty. A [writeConcernError] if there would have to be more
    members. *)
