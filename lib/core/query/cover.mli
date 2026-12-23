(** The few cells in which all of an area is, or of what several have in common.

    {[
      let around = Query.Area.cap (Query.Globe.point 13.4 52.5) ~least:0. ~most:(Query.Globe.chord_of (5000. /. Query.Globe.earth)) in
      Query.Cover.cells Query.Cell.sphere [ around ] ~most:16
    ]} *)

type side = Area.where = Outside | Border | Inside

val side : Cell.frame -> Area.t list -> Cell.t -> side
(** Whether a cell has nothing of an area, some of it, or nothing else. It says [Border] when in doubt. *)

val cells : ?from:(Cell.t * bool) list -> Cell.frame -> Area.t list -> most:int -> (Cell.t * bool) list
(** No more than about [most], in the order of their keys, and whether each is inside. Where there is still room, those on the
    border are divided.
    @param from fewer of them, to be divided further *)
