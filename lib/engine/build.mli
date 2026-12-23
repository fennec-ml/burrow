(** Gives a new index the entries of the documents that are there already.

    They are gathered, sorted, and put down from the first key to the last, so that each page of the index is written once and
    gets full. What does not fit in memory goes into a file meanwhile. Others can write all the time: they keep up the entries of
    the documents that they write, and tell {!Catalog.index.building}, so that nothing older is put there afterwards. *)

type way = {
  store : Store.t;
  read : 'a. ([ `R | `W ] Catalog.work -> 'a) -> 'a;
  write : 'a. (Write.work -> 'a) -> 'a;  (** done once, or not at all *)
  pause : unit -> unit;  (** in between *)
}
(** In a transaction for each, or all in one. *)

val within : Store.t -> Write.work -> way

val fill : ?share:int -> Write.t -> way -> Catalog.collection -> Catalog.index -> unit
(** @param share bytes of memory for entries, 64 MB
    @raise Query.Refused.Refused if a document cannot be in it, or two have the same key where that may not be. *)
