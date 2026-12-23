(** Numbers as text, a table that is small and can be looked at: every character holds five bits of a number, the lowest first, and a
    sixth says that more follow. JavaScript's source maps are written like this.
    {[ let r = Packed.read "gB" in Packed.number r = 32 ]} *)

type t

val read : string -> t
val finished : t -> bool
val number : t -> int

val signed : t -> int
(** One that can be negative: 0, 1, -1, 2, … are written as 0, 2, 1, 4, …. *)

val each : t -> (unit -> unit) -> unit
(** Does that until all is read. *)
