(** Shapes against shapes. As in MongoDB, polygons that only touch have nothing in common, and a line along the border of a
    polygon is in it if it has the inside to its left.

    {[
      Overlap.within (Area.figure berlin) (Area.figure tiergarten) (* tiergarten is in berlin *)
    ]} *)

val within : Area.figure -> Area.figure -> bool
(** Whether the second is wholly in the first, a polygon. *)

val meet : Area.figure -> Area.figure -> bool
