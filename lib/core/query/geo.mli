(** Places: GeoJSON shapes on the sphere, where the edge between two corners is the shortest way, and plain
    [[longitude, latitude]] pairs. By geometry alone, without an index. A field may hold several. *)

val within : Bson.t -> Bson.t -> bool
(** The test of [$geoWithin]: [$geometry], [$box], [$center], [$centerSphere] or [$polygon]. *)

val intersects : Bson.t -> Bson.t -> bool
(** The test of [$geoIntersects]. *)

type centre
(** What [$near] is given: a point, how to measure and between which distances. *)

val centre : all:(string * Bson.t) list -> string * Bson.t -> centre
(** From [$near] or [$nearSphere] and its operand; [all] are the operators beside it. Metres for GeoJSON; for a plain pair
    the distance on the plane, or radians with [$nearSphere]. *)

val near : centre -> Bson.t -> bool
(** Of several places in a value the nearest has to be in range. *)

val is_in_range : centre -> float -> bool

val distance : centre -> Bson.t -> float
(** To the nearest point of a shape; infinite for what is no place. *)

val nearest : centre -> Bson.t -> float * Bson.t
(** The same, and the place itself. *)
