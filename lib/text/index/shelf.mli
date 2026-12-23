(** The parts of an index, and how several of them become one.

    New documents get a part of their own, which is quickly written. Once there are eight parts of about the same size, they are joined into one that takes their
    place, so that there are never more than some dozens to look into, and what was removed goes. That is done a little with each write, however large the
    parts are: nobody has to wait for it. *)

type t

val read : Table.t -> t
val save : Table.t -> t -> unit
val parts : t -> Segment.t list
(** From the first documents to the last. *)

val next : t -> int
(** The number that the next document gets. *)

val languages : t -> string list
(** Those that some document is or was in. *)

val add : Table.t -> t -> (Segment.writer -> first:int -> (string * Score.string_ array) list * Language.t list) -> t
(** The function writes all the words of some documents, whose numbers go up from [first], and gives the ids of these with their strings, and their
    languages. *)

val remove : Table.t -> t -> string -> t
(** A document, by its id, if it is there. *)

val settle : Table.t -> t -> work:int -> t
(** Joins parts where there are too many, by so many bytes. *)

val one_part : Table.t -> t -> work:int -> t option
(** Joins them all. [None] once they are. *)
