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

val is_text : Bson.t -> bool
(** Whether this condition is a [$text]. *)

val on : string -> string -> Bson.t -> Bson.t
(** The condition that says this of a field, with this operator. *)

val apart : Bson.t -> Bson.t list
(** The parts of one that asks for several at once. *)

val together : Bson.t list -> Bson.t
val selector : ?collation:Query.Collation.t -> Bson.t -> Bson.t

val by_path : Bson.t -> Bson.t
(** One like that, with its conditions in the order of their fields. So MongoDB has them once it has looked for indexes that know the fields. *)

val in_place_of_text : string * Bson.t -> Bson.t -> Bson.t
(** The selector with this in the place of its [$text]. *)

val without_text : Bson.t -> Bson.t
(** What the other branches of an [$or] ask, or something that no document meets if there are none. *)
