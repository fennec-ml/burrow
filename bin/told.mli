(** What a running server is told from outside, with signals: to end, and to go on with another file for its log. *)

type t = {
  heard : Eio.Condition.t;
  mutable ends : bool;
  mutable rotates : bool;
  mutable by : (string * int) option;  (** the signal that it is to end by *)
  mutable at_once : unit -> unit;  (** what has to be done even so if it is to end for the second time *)
}

val make : unit -> t

val listen : t -> unit
(** SIGTERM, SIGINT and SIGHUP end it, and a second one of them at once. SIGUSR1 is for the log. *)

val finish : t -> unit

val wait : t -> rotate:(unit -> unit) -> (string * int) option
(** Until it is to end. *)
