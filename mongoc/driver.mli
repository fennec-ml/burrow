(** Collections on a server, as {!Burrow_db} wants them. *)

val connect : Burrow_db.Driver.t

val install : unit -> unit
(** For all [mongodb://] addresses from here on. *)
