(** What a server shows to its clients, and what it wants to see of them. *)

val server : Settings.tls -> Tls.Config.server
(** Reads the files.
    @raise Settings.Refused *)

val client : Settings.tls -> Tls.Config.client
(** For who asks the server that has these settings, from beside it. *)
