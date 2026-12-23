(** The log, whose lines are as [mongod] writes them: programs that start one wait for some of these, by their text or number.

    {v
    {"t":{"$date":"2026-12-23T02:49:41.588+01:00"},"s":"I",  "c":"NETWORK",  "id":23016,   "ctx":"listener","msg":"Waiting for connections","attr":{"port":27017}}
    v}

    On a terminal, where a person reads it, it has few lines, in plain words. *)

type t
type severity = Info | Warning | Error | Fatal | Debug

val make : Settings.log -> t
(** @raise Unix.Unix_error if there can be no such file *)

val say : t -> ?severity:severity -> ?startup:bool -> string -> int -> context:string -> string -> (string * Bson.t) list -> unit
(** [say log "NETWORK" 23016 ~context:"listener" "Waiting for connections" [ ("port", Int 27017) ]].
    @param startup it is a warning that [getLog] and mongosh show to who logs in later *)

val tell : t -> string -> bool
(** Says this to the person at the terminal, or is [false] if there is none. *)

val recent : t -> string -> (int * string list) option
(** See {!Burrow_server.Program}. *)

val rotate : t -> unit
(** Goes on in a new file, and leaves the old one under another name, or goes on in the one that has the name now.
    @raise Unix.Unix_error *)
