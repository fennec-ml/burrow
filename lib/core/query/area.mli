(** What places are searched in, prepared so that the test of a point is cheap: it looks at a few edges of a polygon, however
    many there are. All of it is plain data, which other interpreters than this one can read.

    {[
      let around_berlin = Query.Area.cap (Query.Globe.point 13.405 52.52) ~least:0. ~most:(Query.Globe.chord_of (5000. /. Query.Globe.earth)) in
      Query.Area.at around_berlin 13.377 52.516 = Inside
    ]} *)

(** The edges of shapes on a square, a face of {!Cube} or the plane, where all of them are straight lines. *)
type piece = {
  face : int;  (** {!Cube.faces} for the plane *)
  around : int;  (** how often the border goes around the lower left corner of the face, counterclockwise *)
  counts : int;  (** the bits of that number that say of a point that it is inside: all for polygons, the last one where a
                     border that crosses itself has an outside in its middle, and none for lines *)
  near : float;  (** what is not farther than this from an edge may be on it; on the plane 0, for there the edge itself is in the area *)
  from : float;  (** the left end, where the first band begins *)
  until : float;  (** the right end *)
  width : float;  (** of a band *)
  low : float;  (** the least and the greatest [v] of all edges *)
  high : float;
  starts : int array;  (** where each band begins among the edges; one more has the end *)
  edges : float array;  (** four for each: from where, [u] and [v], to where. It is in every band that it touches *)
  names : int array;  (** of each: its number among all edges of the shapes; -1 if it stands for one that is on no face *)
}

(** @canonical Burrow_core.Query.Area.t *)
type t =
  | Box of float array  (** least x and y, greatest x and y *)
  | Disc of float array  (** x, y, and the least and greatest distance from there *)
  | Flat of piece
  | Cap of float array  (** a point on the sphere, x, y and z, and the least and greatest {!Globe.chord} from it *)
  | Round of piece list

type figure = {
  shape : Shape.t;
  circle : Globe.circle;  (** that it is in *)
  pieces : unit -> piece list;  (** those of its edges, on the faces that it reaches; made when somebody asks first *)
}
(** A shape on the sphere, prepared. The edges of a polygon have numbers through all rings, each that of its first corner. Of a
    shape that is all but a ring, the pieces are those of the ring.

    @canonical Burrow_core.Query.Area.figure *)

val figure : Shape.t -> figure

val round : figure list -> t
(** All that is in any of them. *)

val flat : (float * float) array -> t
(** A polygon on the plane by its corners. Where its border crosses itself, what it goes around twice is outside. *)

val cap : Globe.t -> least:float -> most:float -> t

type where =
  | Outside
  | Border  (** of something on the sphere, or so near that only {!Geo} can say on which side *)
  | Inside

val at : t -> float -> float -> where
(** Where a point is: longitude and latitude, or x and y on the plane. *)

val at_point : t -> Globe.t -> where
(** The same for a point on the sphere, which no flat area has. *)

val in_figure : figure -> Globe.t -> where

val far : float -> float -> float -> float -> float
(** The distance on the plane between [x], [y] and another point. *)

(** {2 Pieces and their edges} *)

val near : float
(** As far as that from a border on the sphere it is uncertain where a point is: a centimetre and a half. *)

val in_piece : piece -> float -> float -> where

val comes_near : piece -> float -> float -> float -> bool
(** Whether some of the border is in the square around a point, so wide to each side. If not, all of that is on one side of it. *)

val pairs : figure -> figure -> (int -> int -> unit) -> unit
(** The edges of two shapes that may touch each other, by their numbers: all that do, and some of them more than once. *)

val own_pairs : figure -> (int -> int -> unit) -> unit
(** The same for the edges of one shape. *)
