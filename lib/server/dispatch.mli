(** The way of every command: what it is, who may do it, which transaction or retried write it is part of, and what goes with
    its answer. *)

val run : Server.t -> Peer.t -> Running.t -> size:int -> documents:string list -> Bson.t -> Answer.t
(** The whole answer, the refusal too.
    @param size the bytes that the command had
    @param documents those that {!Frame.message} has beside it
    @raise Access.Denied
    @raise exn for what should not happen, like a broken disk *)
