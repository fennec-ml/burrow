(** What GeoJSON describes, on the sphere: every edge is the shortest way between its corners.

    {[
      let square = Shape.polygon [ Array.map (fun (x, y) -> Sphere.point x y) [| (0., 0.); (0., 1.); (1., 1.); (1., 0.) |] ] in
      Shape.distance (Sphere.point 0.5 0.5) square = 0.
    ]} *)

type t =
  | Point of Sphere.t
  | Line of Sphere.t array
  | Polygon of Sphere.t array list  (** the border and the holes. The first corner is not repeated; the inside is to the left *)

val polygon : ?as_drawn:bool -> Sphere.t array list -> t
(** Of the two sides of a border the smaller one is inside, whichever way it is drawn, unless [as_drawn] says that it is the
    left one. *)

val next : 'a array -> int -> 'a
(** The corner after this one, and after the last the first. *)

val holds : Sphere.t array list -> Sphere.t -> bool
(** Whether a point is in a polygon. It looks at every edge; {!Area} does not. *)

val distance : Sphere.t -> t -> float
(** The angle to the nearest point of a shape. *)
