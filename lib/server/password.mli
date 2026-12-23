(** Which passwords can be used.

    A client sends proof of a password in the form that SASLprep gives it, which writes signs that look alike in the same way.
    Burrow does not have the tables for that. It takes the signs that stay as they are, which are those that a keyboard gives,
    and refuses others now, for no login could succeed with them. *)

val check : string -> unit
(** @raise Query.Refused.Refused *)
