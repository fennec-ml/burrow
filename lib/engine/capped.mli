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
