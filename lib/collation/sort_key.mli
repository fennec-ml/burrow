(** Bytes that are in the order of the texts that they are made of. They are the same as those of ICU, Unicode's library that MongoDB
    asks, byte for byte: MongoDB shows them. *)

val make : Order.t -> Query.Collation.settings -> string -> string
(** The sort key of a text. Each level of strength is a part of it: letters, then accents, then small and capital ones.
    {[ make order { settings with strength = 1 } "abc" = "\x29\x2b\x2d" ]} *)

val collation : Order.t -> Query.Collation.settings -> Query.Collation.t
(** The same, but with {!Plain} for the texts that it is enough for. *)
