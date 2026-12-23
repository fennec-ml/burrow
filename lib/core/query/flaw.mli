(** What is wrong with a polygon that MongoDB does not take: a border that crosses or touches itself, a hole that is not wholly
    inside, holes that overlap. A hole may touch the border in one corner, and other holes in several, but no two have an edge in
    common.

    {[ Query.Flaw.find (Query.Area.figure (Query.Shape.polygon [ bow_tie ])) = Some "Edges 0 and 2 cross" ]} *)

val find : Area.figure -> string option
(** [None] if nothing is. *)
