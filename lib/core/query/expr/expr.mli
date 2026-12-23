type t

type vars = (string * Bson.t ref) list
(** Variables from outside, as [$lookup] gives its pipeline. *)

val compile : ?vars:vars -> ?late:bool -> Bson.t -> t
(** What is constant is computed at once, and what fails there is refused before there is a document.
    @param late everything is left until there is one, as in an update
    @raise Refused.Refused for an operator that does not exist or arguments it does not take *)

val run : t -> Bson.t -> Bson.t
(** The value for a document, or {!missing}.
    @raise Refused.Refused where MongoDB fails too: a string in [$add], a division by zero. *)

val fields : Bson.t -> string list option
(** The top-level fields that an expression, or a document of several, reads; [None] for the whole document. *)

val missing : Bson.t
(** Stands for the absence of a value. Compare with [==]. *)

val truthy : Bson.t -> bool
(** Everything but false, zero, null and {!missing}. *)
