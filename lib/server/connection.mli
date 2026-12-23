(** One client after the other's back: reads its commands, has them done, and sends the answers. *)

val serve : Server.t -> _ Eio.Flow.two_way -> local:bool -> reached:string Lazy.t -> hear:(Event.t -> unit) -> string -> unit
(** Until the client goes, or the server ends.
    @param local it comes from this machine *)
