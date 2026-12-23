(** How a client says who it is: the commands [saslStart], [saslContinue] and [logout], with {!Scram}. *)

type t
(** Of one connection. *)

val commands : string list
val start : Server.t -> Peer.t -> t

val missing : t -> bool
(** It has to log in, and has not done so. *)

val begin_ : t -> Bson.t -> Answer.t
val go_on : t -> Bson.t -> Answer.t
(** Both raise {!Scram.Failed}, which does not say why. *)

val out : t -> unit

val with_hello : t -> Bson.t -> Answer.t
(** What the answer to [hello] says about it. *)
