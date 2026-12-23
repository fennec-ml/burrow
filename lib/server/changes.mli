(** Change streams, read from the logs.

    {[
      let changes = Changes.open_ databases (Collection ("shop", "orders")) spec stages in
      Changes.next changes ~docs:100 ~wait:1.
    ]} *)

type t

(** Of all databases, of one, or of a collection in one. None of them need be there. *)
type scope = Everything | Database of string | Collection of string * string

val scope : db:string -> collection:string option -> Bson.t -> scope
(** What [$changeStream] is about, by its options and by where it is asked.
    @raise Query.Refused.Refused *)

val open_ : Burrow.Databases.t -> scope -> ?vars:Query.Expr.vars -> Bson.t -> Bson.t list -> t
(** With the options of [$changeStream] and the stages after it. It begins with what is written from now on, unless they say
    otherwise.
    @raise Query.Refused.Refused *)

val next : t -> ?pace:(unit -> unit) -> docs:int -> wait:float -> unit -> string list
(** Up to so many events, encoded. If there are none it waits so many seconds for the first one. *)

val close : t -> unit
(** Nobody reads it any more. *)

val resume_token : t -> Bson.t
(** Of the last event that was given, or behind all that it has looked at. *)

val at_end : t -> bool
(** What it was about is gone, and it has said so. *)
