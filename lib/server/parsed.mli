(** A selector as MongoDB shows it once it has read it, in [explain] and to a profiler: every condition with its operator, all in one
    [$and], and in the same order however they were written.

    {[
      Parsed.selector (Bson.doc [ ("name", Bson.str "Ada"); ("age", Bson.doc [ ("$ne", Bson.int 5) ]) ])
      (* { $and: [ { name: { $eq: "Ada" } }, { age: { $not: { $eq: 5 } } } ] } *)
    ]} *)

open Burrow

val conditions : ?collation:Query.Collation.t -> Bson.t -> Bson.t list
(** All of which have to hold: none for a selector that every document meets. *)

val is_never : Bson.t list -> bool
(** Whether these are the conditions that no document meets, [{$alwaysFalse: 1}]. *)

val is_near : Bson.t -> bool
(** Whether this condition is a [$near] or [$nearSphere], which gives an order as well. *)

val together : Bson.t list -> Bson.t
val selector : ?collation:Query.Collation.t -> Bson.t -> Bson.t
