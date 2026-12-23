(** The parts of an index, and how several of them become one.

    New documents get a part of their own, which is quickly written. Once there are eight parts of about the same size, they are joined into one that takes their
    place, so that there are never more than some dozens to look into, and what was removed goes. That is done a little with each write, however large the
    parts are: nobody has to wait for it. *)

type t

val read : Table.t -> t
val save : Table.t -> t -> unit
val parts : t -> Segment.t list
(** From the first documents to the last. *)

val languages : t -> string list
(** Those that some document is or was in. *)

val add : Table.t -> t -> (string * Score.string_ list) list -> languages:string list -> (string * Postings.writer) list -> t
(** Documents, by their ids and with their strings, and all their words in order, with lists of the numbers from {!next} on. *)

val next : t -> int
(** The number of the next document. *)

val remove : Table.t -> t -> string -> t
(** A document, by its id, if it is there. *)

val settle : Table.t -> t -> work:int -> t
(** Joins parts where there are too many, by so many bytes. *)

val one_part : Table.t -> t -> work:int -> t option
(** Joins them all. [None] once they are. *)
