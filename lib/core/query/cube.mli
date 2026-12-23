(** The earth on the six faces of a cube around it. Seen from the middle of the earth, the shortest way between two points is
    a straight line on every face, and no face has a pole or a date line.

    A face is a square from -1 to 1 in both directions. The point [p] is on [face p], at [q.x /. q.z] and [q.y /. q.z] where
    [q = toward (face p) p].

    {[ let berlin = Query.Globe.point 13.405 52.52 in Query.Cube.(from (face berlin) (toward (face berlin) berlin)) = berlin ]} *)

val faces : int
val face : Globe.t -> int

val toward : int -> Globe.t -> Globe.t
(** The same point for someone who looks at that face from outside: how far to the right, up, and toward them. What is to the
    left of a line stays there. *)

val from : int -> Globe.t -> Globe.t
(** And back. *)
