(** One client after the other's back: reads its commands, has them done, and sends the answers. *)

type endpoint

val endpoint : ?slow_ms:int -> Server.t -> endpoint
(** @param slow_ms commands that take longer are told as {!Event.Slow} *)

val serve : endpoint -> _ Eio.Flow.two_way -> reached:string Lazy.t -> hear:(Event.t -> unit) -> string -> unit
(** Until the client goes. *)
