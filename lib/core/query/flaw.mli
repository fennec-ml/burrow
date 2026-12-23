(** What is wrong with a polygon that MongoDB does not take: a border that crosses or touches itself, a hole that is not wholly
    inside, holes that overlap. A hole may touch the border or another hole in one corner. *)

val find : Sphere.t array list -> Area.piece list -> string option
(** [None] if nothing is. The pieces are those of the polygon alone. *)
