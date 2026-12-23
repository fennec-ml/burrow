(** The way of every command: what it is, who may do it, which transaction or retried write it is part of, and what goes with
    its answer. *)

exception Denied
(** The user may not do it. *)

val run : Server.t -> Peer.t -> Running.t -> size:int -> Bson.t -> Answer.t
(** The whole answer, the refusal too.
    @param size the bytes that the command had
    @raise Denied
    @raise exn for what should not happen, like a broken disk *)
