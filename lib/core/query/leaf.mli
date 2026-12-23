(** What a point is to MongoDB, once it is held against shapes on the earth: not a point but the square of about a centimetre that it
    is in, the smallest that the library S2 knows. So a point on a border is in what is on either side of it.

    {[
      Query.Leaf.of_point (Query.Globe.point 180. 1.) <> Query.Leaf.of_point (Query.Globe.point (-180.) 1.) (* one on each side of the date line *)
    ]} *)

type t = { side : int; i : float; j : float }
(** On which side of a cube around the earth, and its number there in both directions. *)

val of_point : Globe.t -> t

val corners : t -> Globe.t array
(** With the inside to the left. *)

val border : t -> Globe.t array
(** The way around it: the corners, and the first one again. *)

val has : t -> Globe.t -> bool
(** With its border. Rounding may put a point beside its own square, as it does with those at 90 degrees west near the north pole. *)
