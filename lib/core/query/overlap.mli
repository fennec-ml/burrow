(** Shapes against shapes, as MongoDB decides it with the help of S2: see {!Side} for what lies on a border, and {!Leaf} for
    points.

    {[
      Query.Overlap.within (Query.Area.figure berlin) (Query.Area.figure tiergarten) (* tiergarten is in berlin *)
    ]} *)

val within : Area.figure -> Area.figure -> bool
(** Whether the second is wholly in the first, a polygon. *)

val meet : Area.figure -> Area.figure -> bool
(** Whether they have something in common. *)
