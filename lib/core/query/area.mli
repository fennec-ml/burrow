(** What places are searched in, prepared so that the test of a point is cheap: it looks at a few edges of a polygon, however
    many there are. All of it is plain data, which other interpreters than this one can read.

    {[
      let around_berlin = Area.cap (Globe.point 13.405 52.52) ~least:0. ~most:(Globe.chord_of (5000. /. Globe.earth)) in
      Area.holds around_berlin 13.377 52.516
    ]} *)

(** The edges of shapes on a square, a face of {!Cube} or the plane, where all of them are straight lines. *)
type piece = {
  face : int;  (** {!Cube.faces} for the plane *)
  around : int;  (** how often the border goes around the lower left corner of the face, counterclockwise *)
  counts : int;  (** the bits of that number that say of a point that it is inside: all for polygons, the last one where a
                     border that crosses itself has an outside in its middle, and none for lines *)
  near : float;  (** what is not farther than this from an edge is on it, and that is in the area *)
  from : float;  (** the left end, where the first band begins *)
  width : float;  (** of a band *)
  low : float;  (** the least and the greatest [v] of all edges *)
  high : float;
  starts : int array;  (** where each band begins among the edges; one more has the end *)
  edges : float array;  (** four for each: from where, [u] and [v], to where. It is in every band that it touches *)
  names : int array;  (** of each: its number among all edges of the shapes; -1 if it stands for one that is on no face *)
}

type t =
  | Box of float array  (** least x and y, greatest x and y *)
  | Disc of float array  (** x, y, and the least and greatest distance from there *)
  | Flat of piece
  | Cap of float array  (** a point on the sphere, x, y and z, and the least and greatest {!Globe.chord} from it *)
  | Round of piece list

type figure = { shape : Shape.t; pieces : piece list Lazy.t  (** on the faces that it reaches *) }
(** A shape on the sphere with its edges. *)

val figure : Shape.t -> figure

val round : figure list -> t
(** All that is in any of them, and what is nearer than half a centimetre to a border. *)

val flat : (float * float) array -> t
(** A polygon on the plane by its corners. Where its border crosses itself, what it goes around twice is outside. *)

val cap : Globe.t -> least:float -> most:float -> t

val holds : t -> float -> float -> bool
(** Whether a point is in it: longitude and latitude, or x and y on the plane. *)

val has : t -> Globe.t -> bool
(** The same for a point on the sphere, which no flat area has. *)

val near : float
(** The half centimetre, in radians. *)

val far : float -> float -> float -> float -> float
(** The distance on the plane between [x], [y] and another point. *)

(** {2 Pieces and their edges} *)

type where = Outside | Against | Along | Inside

val where : piece -> float -> float -> du:float -> dv:float -> where
(** Of a point that one passes in the direction [du], [dv]. On the border one goes along with it, the inside to the left, or
    against it. *)

val comes_near : piece -> float -> float -> float -> bool
(** Whether some of the border is in the square around a point, so wide to each side. If not, all of that is on one side of it. *)

type edge = { u1 : float; v1 : float; u2 : float; v2 : float }

val edge : piece -> int -> edge

val each : piece -> (int -> edge -> unit) -> unit
(** Once, and without those that stand for others. *)

val beside : piece -> edge -> (edge -> unit) -> unit
(** The edges that may touch this one, some of them more than once. *)

val pairs : piece -> (int -> int -> unit) -> unit
(** Two edges that may touch each other, some of them more than once. *)

val around_left : piece -> int -> int
(** How often the border goes around what is to the left of the middle of an edge. *)
