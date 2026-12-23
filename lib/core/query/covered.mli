(** Where an index of places has what can be in an area: the cells that cover it, as ranges of keys.

    {[
      let c = Query.Covered.make Query.Cell.sphere [ around_berlin ] ~points:true in
      List.partition snd c.ranges (* only places that are in it, and some that are and some that are not *)
    ]} *)

type t = private {
  areas : Area.t list;  (** what all of them have in common *)
  cells : (Cell.t * bool) list;
  ranges : (Bounds.range * bool) list;  (** in their order and apart, and of each whether all in it are inside of the areas *)
}

val asked : Cell.frame -> Selector.condition -> (Area.t * bool) option
(** Where the places have to be, if an index can say so, and whether a point there is all that is asked for. On the earth it knows
    circles and GeoJSON, on a plane circles and flat shapes, as MongoDB's do. *)

val make : Cell.frame -> Area.t list -> points:bool -> t
(** With few cells. [points]: nothing else is in the index. *)

val finer : Cell.frame -> t -> points:bool -> entries:int -> t
(** With as many as pay, if so many entries are in these. *)

val all : t -> Bounds.t
