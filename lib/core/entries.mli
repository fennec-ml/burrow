(** The entries of an index in memory, by their keys: a value that never changes, from which each write makes another. A key can
    lead to several documents, each of which is known by its place in the order of insertion. *)

type t

val empty : t

val size : t -> int
(** How many entries it has. This costs nothing, and {!count} hardly more than {!find}. *)

exception Taken

val add : ?alone:bool -> string -> int -> t -> t
(** It must not be there.
    @raise Taken if it wants to be [alone] and the key has another one already *)

val remove : string -> int -> t -> t
(** It has to be there. *)

val find : string -> t -> int option
(** The first of those that have this very key. *)

val count : t -> _ Query.Plan.scan -> int
(** In its ranges, whatever it asks of the values, as the next two. *)

val iter : (int -> unit) -> t -> _ Query.Plan.scan -> unit
(** All the places, in no order that means anything. *)

val read : (t * _ Query.Plan.scan) list -> (int -> 'a) -> 'a Seq.t
(** This of every place, in the order of the keys, or backwards; those of one key always as they were inserted. All runs are
    merged. A document comes as often as it has entries there. *)
