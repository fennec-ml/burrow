(** What the operators of an update do to the fields of a document, each at the end of its path, as a tree of the places.

    Paths that begin alike share their beginning. Two that end in the same place, or one inside of the other, are a conflict, and
    some only turn out to be one when a document is there: an element can be meant by its number, as the matched one, and by
    filters. *)

type filter = { identifier : string; test : Bson.t -> bool; mutable used : bool }
(** One of the [arrayFilters], and that of [$[]], which every element passes. *)

type tree =
  | Leaf of Operator.t
  | Fields of { named : t; matched : tree option  (** at [$] *) }  (** also of the elements of an array by their numbers *)
  | Elements of { array : string;  (** the path to it *) picked : (filter * tree) list  (** what is to be done to those that pass *) }

and t = (string * tree) list
(** In the order in which the fields are taken. *)

type step = Field of string | Matched  (** [$] *) | Filtered of string  (** [$[x]], and [$[]] with nothing for [x] *)

val in_reverse : (string * 'a) list -> (string * 'a) list
(** Paths from the last one to the first. One that comes before all others needs no way through them, so with very many this is the
    order to {!add} them in. *)

val add : filter:(string -> filter) -> conflict:(string -> exn) -> Operator.t -> string -> step list -> t -> t
(** One operator more, at a path that begins with the name of a field. [filter] finds the filter with an identifier, and
    [conflict] is what is raised, given the place. *)

val apart : tree -> tree list
(** The same, but each path by itself, as far as they are made of names. *)

val positional : t -> bool
(** Whether there is a [$] in it. *)

val apply : Operator.context -> t -> (string * Bson.t) list -> (string * Bson.t) list
(** The very same fields, by [==], when nothing changes.
    @raise Refused.Refused *)

val delta : Operator.context -> t -> before:(string * Bson.t) list -> after:(string * Bson.t) list -> Delta.t
(** What {!apply} did. *)
