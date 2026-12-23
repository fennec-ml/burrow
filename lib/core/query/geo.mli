(** What selectors ask about places, which are {!Geojson} or plain [[longitude, latitude]] pairs. An array may hold several. *)

type t = {
  area : Area.t;  (** where the points are that pass *)
  holds : Bson.t -> bool;  (** the test of a field's value, whatever it is *)
}

val places : Bson.t -> (Bson.t * Geojson.t) list
(** Those that a value has: itself, and the elements of an array. What is none is left out, but one can have a {!Geojson.flaw}. *)

val within : string -> Bson.t -> t
(** From [$geoWithin], or its older name [$within], and the operand: [$geometry], [$centerSphere], or on the plane [$box], [$center] and
    [$polygon]. *)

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

val is_measured_on : plane:bool -> centre -> bool
(** Whether an index on a plane, or else one on the earth, can say what is near. *)

val centre : all:(string * Bson.t) list -> string * Bson.t -> centre
(** From [$near] or [$nearSphere] and its operand; [all] are the operators beside it. A plain pair is on the plane with [$near]
    and on the sphere with [$nearSphere]. *)

val nearest : centre -> Path.t -> Bson.t -> float * Bson.t
(** How far the nearest place in a field of a document is, and which it is; infinite if there is none. *)

val is_in_range : centre -> float -> bool
(** A little more is in range, so that a distance that was found is a bound that has the same place in it, whoever measures it. *)
