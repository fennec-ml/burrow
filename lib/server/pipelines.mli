(** [aggregate]. *)

open Burrow

val fields : (string * Fields.kind) list

val databases : Ask.t -> string list
(** What the pipeline is about: its database, or ["*"]. *)

val writes : Ask.t -> bool
(** Whether it ends with [$out] or [$merge]. *)

val stages : Ask.t -> Bson.t list
(** The pipeline of the command.
    @raise Query.Refused.Refused if it is none *)

val stream : Ask.t -> string option -> Bson.t -> Bson.t list -> Change_options.t * Change_stages.t
(** What a change stream is asked for, of a collection or of all: with what is given to [$changeStream], and the stages behind it.
    @raise Query.Refused.Refused *)

val into : Ask.t -> vars:Query.Vars.t -> (Engine.t * Engine.collection) option -> Bson.t list -> unit
(** Has these stages write what comes of this collection, or of one that is not there, as the last of them says. *)

val aggregate : explain:(Ask.t -> Answer.t) -> Ask.t -> Answer.t
(** @param explain for one that says [explain: true] *)
