(** One client: its messages, its login and the answers. *)

(** What an endpoint is set up with. *)
type endpoint = {
  server : Commands.server;
  logins : (string, Scram.credential * Role.t list) Hashtbl.t;  (** empty if nobody has to log in *)
  secret : string;
  slow_ms : int option;
  heard : Event.t -> unit;
  open_ : int Atomic.t;
}

val serve : endpoint -> _ Eio.Flow.two_way -> peer:string -> unit
(** Until the client goes, or sends what is no message. *)
