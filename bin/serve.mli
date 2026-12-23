(** The server, from its first word to its last. *)

val build : Bson.t
(** Which Burrow this is, and which MongoDB it takes itself for. *)

val refuse : Log.t -> int * string -> int
(** Says why there is no server, and returns the exit code for it. *)

val run : ?first:First_start.t -> Settings.t -> arguments:string list -> ready:(unit -> unit) -> int
(** Returns once it has ended, with the exit code: what [mongod] has for the same reason.
    @param first is to be done before others can come
    @param arguments as they stood on the command line
    @param ready is called when clients can come
    @raise Settings.Refused if there can be no log *)
