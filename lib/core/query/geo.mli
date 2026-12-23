(** What selectors ask about places, which are {!Geojson} or plain [[longitude, latitude]] pairs. An array may hold several. *)

type t = {
  area : Area.t;  (** where the points are that pass *)
  holds : Bson.t -> bool;  (** the test of a field's value, whatever it is *)
}

val within : Bson.t -> t
(** From the operand of [$geoWithin]: [$geometry], [$centerSphere], or on the plane [$box], [$center] and [$polygon]. *)

val intersects : Bson.t -> t
(** From the operand of [$geoIntersects]. *)

(** {2 Distances} *)

type centre = {
  around : Area.t;  (** a [Cap] or a [Disc] *)
  radian : float;  (** what distances are measured in: metres on the earth for GeoJSON, else radians, or units of the plane *)
  is_geojson : bool;
  min : float;
  max : float;
}
(** What [$near] is given: a point, how to measure and between which distances. *)

val centre : all:(string * Bson.t) list -> string * Bson.t -> centre
(** From [$near] or [$nearSphere] and its operand; [all] are the operators beside it. A plain pair is on the plane with [$near]
    and on the sphere with [$nearSphere]. *)

val nearest : centre -> Bson.t -> float * Bson.t
(** How far the nearest place in a value is, and which it is; infinite if there is none. *)

val distance : centre -> Bson.t -> float
val is_in_range : centre -> float -> bool

val near : centre -> t
(** Of several places in a value the nearest has to be in range. *)
