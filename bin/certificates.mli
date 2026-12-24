(** What a server shows to its clients, and what it wants to see of them. *)

val server : Settings.tls -> Tls.Config.server
(** Reads the files.
    @raise Settings.Refused *)

val address : Settings.tls -> host:string -> string * string
(** The name by which a client has to call the server, which is [host] if the certificate has none, and what else its address needs. *)

val client : Settings.tls -> Tls.Config.client
(** For who asks the server that has these settings, from beside it. *)
