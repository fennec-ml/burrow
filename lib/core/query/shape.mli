(** What GeoJSON describes, on the sphere: every edge is the shortest way between its corners.

    {[
      let square = Query.Shape.polygon [ Array.map (fun (x, y) -> Query.Globe.point x y) [| (0., 0.); (0., 1.); (1., 1.); (1., 0.) |] ] in
      Query.Shape.distance (Query.Globe.point 0.5 0.5) square = 0.
    ]} *)

type t =
  | Point of Globe.t
  | Line of Globe.t array
  | Polygon of Ring.t list  (** the border and the holes *)
  | Drawn of { border : Ring.t; is_inside : bool }  (** what is inside of a border, or else all but that *)
(** @canonical Burrow_core.Query.Shape.t *)

val polygon : Globe.t array list -> t
(** Of the two sides of a border the smaller one is inside, whichever way it is drawn. *)

val drawn : Globe.t array -> t
(** What is to the left of a border, even if that is most of the earth. *)

val circle : t -> Globe.circle
(** One that has all of it. *)

val holds : t -> Globe.t -> bool
(** Whether a point is in a polygon. It looks at every edge; {!Area} does not. *)

val distance : Globe.t -> t -> float
(** The angle to the nearest point of a shape. *)
