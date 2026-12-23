(** The few cells in which all of an area is.

    {[
      let around = Area.cap (Globe.point 13.4 52.5) ~least:0. ~most:(Globe.chord_of (5000. /. Globe.earth)) in
      Cover.cells Cell.sphere around ~most:16
    ]} *)

type side = Outside | Border | Inside

val side : Cell.frame -> Area.t -> Cell.t -> side
(** Whether a cell has nothing of an area, some of it, or nothing else. It says [Border] when in doubt. *)

val cells : Cell.frame -> Area.t -> most:int -> (Cell.t * bool) list
(** No more than about [most], in the order of their keys, and whether each is inside. Where there is still room, those on the
    border are divided. *)
