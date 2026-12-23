(** The time that commands take, by the collection that they are for: what mongotop asks for every second.

    Nothing is noted before somebody asks for the first time, so it costs nothing where nobody does. *)

type t

val make : unit -> t

val note : t -> db:string -> Bson.t -> writes:bool -> seconds:float -> unit
(** A command that is done. *)

val bson : t -> Bson.t
(** Microseconds and counts for each collection, and for each database what belongs to none of them. *)
