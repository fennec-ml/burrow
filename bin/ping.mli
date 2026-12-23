(** Whether a server answers, for a health check where there is nothing but this program. *)

val run : Settings.t -> int
(** Asks at the address that these settings give a server. 0 if it does. *)
