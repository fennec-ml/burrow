(** On which side of a way over the earth a point is, and what follows from that: which ways cross. A way is the shortest one
    between two points.

    A point is never on a way: where all three lie on one great circle, the answer is a side as well, as if every point had been
    moved by next to nothing, always in the same manner. So there are no special cases, and no two answers contradict each other.
    MongoDB asks the library S2, which does it like this, and where corners are whole degrees one can see which side it is.

    {[
      let at lng lat = Query.Globe.point lng lat in
      Query.Side.of_way (at 0. 0.) (at 2. 0.) (at 1. 1.) = 1 (* north of the equator, to the left of who goes east *)
    ]} *)

val of_way : Globe.t -> Globe.t -> Globe.t -> int
(** [of_way a b c]: 1 if [c] is to the left of who goes from [a] to [b], and -1 if it is to the right; 0 only if two of the
    points are the same. *)

val crossing : Globe.t -> Globe.t -> Globe.t -> Globe.t -> int
(** [crossing a b c d]: 1 if the way from [a] to [b] crosses the one from [c] to [d], -1 if not, and 0 if they have an end in
    common. *)

val turns_past : Globe.t -> Globe.t -> Globe.t -> Globe.t -> bool
(** Of two ways with a common end, whether they count as crossing: so that one who enters a closed way through a corner crosses it
    once, and one who only touches the corner twice or not at all. *)

val meeting : Globe.t -> Globe.t -> Globe.t -> Globe.t -> Globe.t
(** Where two ways cross that do. Two that lie on one great circle cross in one of their ends. *)

val upright : Globe.t -> Globe.t -> Globe.t
(** The direction that is at right angles to a way, on its left; of length one. *)

val north : Globe.t -> Globe.t
(** Some direction to begin with when one looks around from a point, but always the same. *)

val in_order : Globe.t -> Globe.t -> Globe.t -> around:Globe.t -> bool
(** Whether one who stands at a point, looks at the first and turns to the left sees the second before the third, or at the same
    time. *)
