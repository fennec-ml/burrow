(** The parameters of a server by the names that MongoDB has for them. *)

val get : Ask.t -> Answer.t
(** [getParameter]. *)

val set : Ask.t -> Answer.t
(** [setParameter]. *)

val start : Server.t -> string -> string -> bool
(** Sets one by its text, before anybody is there: [start server "ttlMonitorSleepSecs" "1"]. Whether there is one with this name.
    @raise Query.Refused.Refused for a value that it cannot have *)
