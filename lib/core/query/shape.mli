(** What GeoJSON describes, on the sphere: every edge is the shortest way between its corners.

    {[
      let square = Shape.polygon [ Array.map (fun (x, y) -> Globe.point x y) [| (0., 0.); (0., 1.); (1., 1.); (1., 0.) |] ] in
      Shape.distance (Globe.point 0.5 0.5) square = 0.
    ]} *)

type t =
  | Point of Globe.t
  | Line of Globe.t array
  | Polygon of Globe.t array list  (** the border and the holes. The first corner is not repeated; the inside is to the left *)

val polygon : ?as_drawn:bool -> Globe.t array list -> t
(** Of the two sides of a border the smaller one is inside, whichever way it is drawn, unless [as_drawn] says that it is the
    left one. *)

val next : 'a array -> int -> 'a
(** The corner after this one, and after the last the first. *)

val holds : Globe.t array list -> Globe.t -> bool
(** Whether a point is in a polygon. Of one that is not far away it looks at every edge; {!Area} does not. Who asks for several
    points gives it the polygon once. *)

val distance : Globe.t -> t -> float
(** The angle to the nearest point of a shape. *)
