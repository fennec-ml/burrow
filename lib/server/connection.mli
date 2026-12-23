(** One client after the other's back: reads its commands, has them done, and sends the answers. *)

type endpoint

val endpoint : Server.t -> endpoint

val serve : endpoint -> _ Eio.Flow.two_way -> local:bool -> reached:string Lazy.t -> hear:(Event.t -> unit) -> string -> unit
(** Until the client goes, or the server ends.
    @param local it comes from this machine *)
