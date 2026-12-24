(** What a scan leads to, in another order. Of each document only the key is kept, and where it lies, or where an entry says that it does: if the entries of a
    {!Scan.type-part} have the key, it is fetched when it is given, and before that only if it is among the first ones so far and has to say whether it counts. *)

type t

val create : wanted:int -> t
(** @param wanted so many, those that are to be passed over among them, or [max_int] for all. The others go sooner or later. *)

val close : t -> unit

val take : ?most:int -> t -> Scan.t -> Query.Selector.test option -> Query.Sorter.t -> Raw.t list
(** Takes in the next ones, and gives back those that C cannot decide about: [sure] says whether it is the selector or the
    key.
    @param most it comes back when about so many documents were looked at, or before *)

val is_full : t -> Scan.t -> bool
(** Whether it has more than are wanted, and does not know of some whether they count. Then [take] takes in no more, but asks these, and that goes on when the scan is
    at its end. *)

val give : t -> Raw.t -> Query.Sorter.t -> bool
(** Takes in one that counts and that no scan has brought here, unless only OCaml can tell its key: then it is to be {!add}ed. *)

val add : t -> Raw.t -> key:string -> unit
(** One of those, if it counts, with [Query.Sorter.t]'s fields as [Key_codec.encode] has them, turned around where it goes down. *)

val taken : t -> int
(** How many it has taken in: all that count, and of those whose entries were enough also some that may not. *)

val sure : t -> int
(** How many of those that it has count for sure. *)

val fetched : t -> int
(** How many documents it has looked up itself. *)

(** When all of the scan was taken in, and it is not full, they come in order. As with {!Scan.next}, it can be none before the end. *)

val at_end : t -> bool

val next : ?only_keys:bool -> ?steps:int -> t -> Query.Selector.test option -> most:int -> Raw.t list
(** Only the selector can say of those that are not [sure] whether they count.
    @param only_keys nobody needs their documents: they are neither looked up nor asked whether they count
    @param steps it comes back when about so many documents were looked at, or before *)

val skip : t -> most:int -> int
(** Passes over so many, whatever they are, without a look at their documents. *)
