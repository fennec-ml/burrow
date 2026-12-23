(** What is recorded of operations, in the databases for which somebody asked for it: how much, and the documents on their way into
    [system.profile] there.

    {[
      Profiles.set profiles "shop" { level = 2; filter = None };
      Profiles.record profiles ~db:"shop" (Bson.doc [ ("op", Bson.str "query"); ("millis", Bson.int 3) ]);
      Profiles.settle profiles (* now it can be read *)
    ]}

    Nobody waits for them: they are written a moment later and together, as soon as others let write. If that takes long, the oldest
    are lost. *)

open Burrow

type filter = { shown : Bson.t; matches : Bson.t -> bool }
type settings = { level : int;  (** 0 to 2, see {!Profiler} *) filter : filter option }
type t

val filter : Bson.t -> filter
(** What is asked of an operation, as in [{ op: "query", millis: { $gt: 30 } }].
    @raise Query.Refused.Refused *)

val nothing : settings

val make : sw:Eio.Switch.t -> usual:settings -> Databases.t -> t
(** With what is [usual] for a database until something else is said. *)

val any : t -> bool
(** Whether there is something to record or to look for in one of them. *)

val of_ : t -> string -> settings
val set : t -> string -> settings -> unit

val over : t -> string -> unit
(** The database is gone, and with it what was set. *)

val prepare : t -> string -> unit
(** Makes the collection {!Burrow.Kind.profile} in this database, if there is none.
    @raise Query.Refused.Refused (48) if there is one that is not capped *)

val record : t -> db:string -> Bson.t -> unit

val settle : t -> unit
(** Returns when what was recorded so far has been written. *)
