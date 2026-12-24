(** Who has which value: the documents for many that each look for a value in the same field of a collection, as a [$lookup] does for all the documents it is
    given. They are found together, each value once and in the order of the entries, which takes much less than a query for each of them.

    {[
      let plan id = Way.plan w shop records (Query.Matcher.compile (Bson.doc [ ("_id", id) ])) order ~reading:true ~wanted:max_int in
      let found = By_value.make w shop records ~plan () in
      By_value.find found [ [ Bson.int 1 ]; [ Bson.int 2; Bson.int 1 ] ] (* that with the first number, and both *)
    ]} *)

type t

val make :
  _ Catalog.work -> Catalog.collection -> Store.db -> ?collation:Query.Collation.t -> ?only:string list -> ?meets:(Raw.t -> bool) ->
  plan:(Bson.t -> Way.plan) -> unit -> t
(** The [plan] for the first value is that for all, if it leads from the values to the documents, and nowhere else.
    @param collation by which the values are compared
    @param only the paths that are asked for, as {!Burrow_raw.Raw.decode} takes them
    @param meets what is asked of a document beside the value *)

val find : t -> Bson.t list list -> Bson.t list option list
(** For each that asks, the documents that have one of its values, as a query of its own would give them. [None] where the entries cannot say it, as for a
    pattern, and for some of them if it is too much for all at once: those have to ask alone. *)

val find_raws : t -> Bson.t list list -> Raw.t list option list
(** The same where they lie. If several look for the same, that is not found again for each of the next batches. *)

val at_once : t -> int
(** How many may ask the next time: one at first, then twice as many each time, but no more than it takes to find a hundred kilobytes. So if somebody wants
    only the first ones of those that ask, no more than half have asked in vain. *)
