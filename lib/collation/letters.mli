(** What C has to know of an order to make nearly all sort keys by itself: collate.c does with it what {!Sort_key.make} does, some thirty times
    as fast. Left to that are a fourth and a fifth level, marks that may have to change places, numbers above a million that are sorted by their
    value, bytes that are no character, and what is behind U+2FFFF. *)

val collation : Order.t -> Settings.t -> Query.Collation.t
(** With the letters if C can do anything with these settings, else without. They are written down by 256 characters, when a text first has one of
    these. *)
