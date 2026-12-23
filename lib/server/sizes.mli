(** How much there is: [collStats] and [dbStats].

    {[
      Sizes.of_collection ~scale:1024 (Option.get (Sizes.of_ ask "orders")) (* [size: 120; count: 1000; avgObjSize: 123; …] *)
    ]} *)

type t = { kind : Burrow.Kind.t; sizes : Burrow.Engine.sizes; unfinished : string list  (** the indexes that are being built *) }

val of_ : Ask.t -> string -> t option
(** Of a collection, if it is there.
    @raise Query.Refused.Refused (166) if it is a view *)

val scale : Bson.t -> int
(** The option of this name, by which sizes are divided. *)

val of_collection : scale:int -> t -> (string * Bson.t) list
(** As [collStats] and [$collStats] tell it. *)

(** {1 Commands} *)

val collection_fields : (string * Fields.kind) list
val collection : Ask.t -> Answer.t
val database_fields : (string * Fields.kind) list
val database : Ask.t -> Answer.t
