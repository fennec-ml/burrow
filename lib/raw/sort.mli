(** The documents of a scan in another order. Only their keys are kept, and where they lie. *)

type t

val create : skip:int -> limit:int -> t
val close : t -> unit

val take : t -> Scan.t -> Query.Selector.test option -> Query.Sorter.t -> Raw.t list
(** Takes in the next batch, and gives back those that C cannot decide about: [sure] says whether it is the selector or the
    key. *)

val add : t -> Raw.t -> key:string -> unit
(** One of those, with {!Query.Sorter.t}'s fields as {!Key_codec.encode} has them, turned around where it goes down. *)

val taken : t -> int
(** How many it has taken in. *)

val at_end : t -> bool

val next : t -> most:int -> Raw.t list
(** Of all that were taken in, in order. As with {!Scan.next}, it can be none before the end. *)
