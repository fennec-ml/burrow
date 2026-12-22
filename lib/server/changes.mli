(** Change streams, read from the log. *)

type t

val open_ : Burrow.Engine.t -> db:string -> only:string option -> Bson.t -> Bson.t list -> t
(** What [$changeStream] says, for one collection [only] or all, and the stages after it.
    @raise Query.Refused.Refused *)

val next : t -> docs:int -> wait:float -> Bson.t list
(** Waits so many seconds for the first one. An update comes with its whole document, and names all of its fields as updated,
    for that is what the log has. *)

val close : t -> unit
(** Who waits for the next one is refused then. *)

val resume_token : t -> Bson.t
val at_end : t -> bool
(** The collection it was for was dropped or renamed. *)
