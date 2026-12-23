(** Collections that have a limit: the oldest documents go as soon as there are too many. The other kinds of collection are
    left alone here, at the price of a glance at what they are.

    {[
      Capped.entered catalog w log 120;
      Capped.too_much catalog w log (* the oldest, which has to go now *)
    ]} *)

val entered : Catalog.t -> [ `W ] Catalog.work -> Catalog.collection -> int -> unit
(** A new document has so many bytes, and the key that {!Place.next} said. *)

val grown : Catalog.t -> [ `W ] Catalog.work -> Catalog.collection -> int -> unit
(** By so many bytes, or less than none, without a new document. *)

val too_much : Catalog.t -> _ Catalog.work -> Catalog.collection -> Raw.t option
(** The oldest document, if there are more than may be. The newest stays in any case. *)

val take_over : Catalog.t -> [ `W ] Catalog.work -> Catalog.collection -> size:int -> unit
(** Gives the documents of a collection that lie by their ids the places that they have in a capped one, in the same order: the newest
    of them that fit into so many bytes, and the others go. Its indexes have to be made anew. *)
