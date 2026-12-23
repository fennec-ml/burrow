(** A closed way over the earth and what is inside of it: the smaller of its two sides, whichever way it is drawn.

    {[
      let ring = Query.Ring.make (Array.map (fun (x, y) -> Query.Globe.point x y) [| (0., 0.); (0., 1.); (1., 1.); (1., 0.) |]) in
      Query.Ring.holds ring (Query.Globe.point 0.5 0.5)
    ]} *)

type t = private {
  points : Globe.t array;  (** the corners, with the inside to the left. The first is not repeated *)
  holds_pole : bool;  (** whether the point is inside from which all others are counted *)
  circle : Globe.circle;  (** what is outside of this is outside of the ring *)
}
(** @canonical Burrow_core.Query.Ring.t *)

val make : Globe.t array -> t
(** From at least three different corners. It is the same array of corners if the inside was to their left. *)

val next : 'a array -> int -> 'a
(** The corner after this one, and after the last the first. *)

val of_edge : ?i:int -> t list -> int -> int * t * int
(** Which ring an edge belongs to that has a number through all of them: the number of the ring, counted from [i], the ring, and the
    number of the edge there, which is that of its first corner. *)

val holds : t -> Globe.t -> bool
(** Whether a point is inside. It looks at every edge; {!Area} does not. *)

(** {2 Two of them}

    Whoever knows which of their edges may touch asks {!touch} for each such pair, and puts the answers together with [lor]. *)

val touch : t -> int -> t -> int -> int
(** What a pair of edges, each by the number of its first corner, says of the two rings: bits, and 0 if they do not touch. *)

val turned : int -> int
(** The same with the rings the other way around. *)

type place = Inside | Outside | Across

val place : int -> t -> t -> place
(** Where the second is as seen from the first, once it is known how they touch. They may have corners and edges in common. *)
