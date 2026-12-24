(** [readConcern] and [writeConcern]: how sure a client wants to be of what it reads and writes.

    With one server they come down to one question, which is whether the disk has it. *)

type levels = Only_local | All_but_snapshot | All  (** of those that a [readConcern] can have, which ones a command can be given with *)

val check_read : Server.t -> Bson.t -> name:string -> levels:levels -> in_transaction:bool -> unit

val unsupported : string -> string -> string -> 'a
(** The command with this name, the level that it was given with, and why it cannot have that. *)

val is_of_snapshot : Bson.t -> bool
(** Whether the command asks for the state of one moment, and is told which. *)

val time_of : Bson.t -> Burrow.Clock.time option
(** The moment, if the command says it. *)

val catch_up : Server.t -> Bson.t -> db:string -> unit
(** Waits until all is there that has the time after which the command wants to read, or an earlier one. *)

val of_write : Server.t -> Bson.t -> Write_concern.t option
(** What the command says, or else what counts for all.
    @raise Query.Refused.Refused before anything is written, for what this server can never do *)

val satisfy : Write_concern.t -> Server.t -> string list -> (string * Bson.t) list
(** After a write to these databases. A [writeConcernError] if there would have to be more members, or if the disk did not take it: it has happened then, and
    nobody knows whether it outlives a power failure. *)

val waited_in_vain : Server.t -> string list -> (string * Bson.t) list
(** That error, after a write that has waited by itself, as with [Full], and has raised [Store.Disk_failed] or may have. *)
