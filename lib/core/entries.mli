(** The entries of an index in memory, by their keys: a value that never changes, from which each write makes another. A key can
    lead to several documents, each of which is known by its place in the order of insertion. *)

type t

val empty : t

val size : t -> int
(** How many entries it has. This costs nothing, and {!count} hardly more than {!find}. *)

val add : string -> int -> t -> t
(** It must not be there. *)

val remove : string -> int -> t -> t
(** It has to be there. *)

val find : string -> t -> int option
(** The first of those that have this very key. *)

val count : t -> _ Query.Plan.scan -> int

val iter : (int -> unit) -> t -> _ Query.Plan.scan -> unit
(** All the places, in no order that means anything. *)

val read : t -> (int -> 'a) -> _ Query.Plan.scan -> 'a Seq.t
(** This of every place, in the order of the keys, or backwards; those of one key always as they were inserted. *)
