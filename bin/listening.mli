(** Opens the addresses where clients can come. *)

exception Impossible of string

val start : Log.t -> Burrow_server.t -> net:_ Eio.Net.t -> Settings.t -> int
(** On every host that the settings name, and at the socket in the file system. Then the log has the line that programs wait for
    which have started the server. Returns the port, which the system may have chosen.
    @raise Impossible if one of them is taken
    @raise Settings.Refused for certificates that cannot be read *)

val why : exn -> string
(** An error of the system in its own words, or any other as OCaml shows it. *)

val socket_file : string -> int -> string
(** Where the socket for this port is in a directory. *)
