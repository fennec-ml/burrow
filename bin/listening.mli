(** Opens the addresses where clients can come. *)

exception Impossible of { said : string; plain : string }
(** Why an address cannot be had: in the words of a [mongod], by which programs know it, and in those for a person, with what to do. *)

val start : Log.t -> Burrow_server.t -> net:_ Eio.Net.t -> Settings.t -> int
(** On every host that the settings name, and at the socket in the file system. Then the log has the line that programs wait for
    which have started the server. Returns the port, which the system may have chosen.
    @raise Impossible if one of them is taken, or not to be had
    @raise Settings.Refused for certificates that cannot be read *)

val why : exn -> string
(** An error of the system in its own words, or any other as OCaml shows it. *)

val socket_file : string -> int -> string
(** Where the socket for this port is in a directory. *)
