(** The parts of an index, and how several of them become one.

    New documents get a part of their own, which is quickly written. Once there are eight parts of about the same size, they are joined into one that takes their
    place, so that there are never more than some dozens to look into, and what was removed goes. That is done a little with each write, however large the
    parts are: nobody has to wait for it. *)

type t

val read : Table.t -> t
(** @raise Query.Refused.Refused for an index that another version wrote *)

val save : Table.t -> t -> unit
val parts : t -> Segment.t list
(** From the first documents to the last. *)

val part_of : t -> int -> Segment.t
(** The one with the document that has this number. *)

val next : t -> int
(** The number that the next document gets. *)

val languages : t -> string list
(** Those that some document is or was in. *)

val add : Table.t -> t -> Draft.t -> without:(string -> bool) -> t * int
(** Another part with the words of these documents, without some of them by their ids, and how many bytes were written for it. *)

val remove : Table.t -> t -> string -> t
(** A document, by its id, if it is there. *)

val settle : Table.t -> t -> work:int -> t
(** Joins parts where there are too many, and clears away those that were joined, by so many bytes. *)

val tidy : Table.t -> t -> all:bool -> work:int -> t option
(** Where nobody searches yet, more of them can wait for being joined, until [all] shall be one, or nearly. [None] if there is nothing to do. *)
