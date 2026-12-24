(** What selectors ask about places, which are {!Geojson} or plain [[longitude, latitude]] pairs. An array may hold several.

    {[
      let around = Bson.(doc [ ("$centerSphere", array [ array [ float 13.4; float 52.5 ]; float (1000. /. Query.Globe.earth) ]) ]) in
      (Query.Geo.within "$geoWithin" around).holds (Bson.array [ Float 13.405; Float 52.502 ])
    ]} *)

type t = {
  area : Area.t;  (** where the points are that pass *)
  holds : Bson.t -> bool;  (** the test of a field's value, whatever it is *)
  point : (float * float) option;  (** the one point that is asked about, for the shapes that have it *)
  vouched : bool;  (** every shape that is there is a valid one, for an index has taken it *)
}
(** @canonical Burrow_core.Query.Geo.t *)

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
  at : float * float;  (** the point itself, longitude and latitude or x and y *)
}
(** What [$near] is given: a point, how to measure and between which distances.

    @canonical Burrow_core.Query.Geo.centre *)

val is_measured_on : Cell.frame -> centre -> bool
(** Whether an index can say what is near.
    @raise Refused.Refused (16433) if it could, but would not take such a point itself *)

val centre : all:(string * Bson.t) list -> string * Bson.t -> centre
(** From [$near] or [$nearSphere] and its operand; [all] are the operators beside it. A plain pair is on the plane with [$near]
    and on the sphere with [$nearSphere]. *)

val reach : centre -> t
(** All that is no farther than the greatest distance, and a little more: who has a place that is {!is_in_range} has one that is here. *)

val nearest : centre -> Path.t -> Bson.t -> float * Bson.t
(** How far the nearest place in a field of a document is, and which it is; infinite if there is none. *)

val is_in_range : centre -> float -> bool
(** A little more is in range, so that a distance that was found is a bound that has the same place in it, whoever measures it. *)
