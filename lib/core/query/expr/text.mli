(** Text as bytes in UTF-8, and its characters: the code points.

    {[
      Text.points "Köln" 5 = 4 && Text.offset "Köln" 2 = 3 && Text.index "Köln" "ln" ~from:0 ~until:5 = 3
    ]} *)

val has : string -> char -> bool
(** Whether this byte is in it. {!String.contains} says the same by an exception, which is slow in JavaScript. *)

val is_lead : char -> bool
(** Whether a character begins with this byte. *)

val next : string -> int -> int
(** Where the character after the one at a byte begins. *)

val previous : string -> int -> int

val points : ?from:int -> string -> int -> int
(** The number of characters before a byte, counted from the beginning or from another one. *)

val offset : ?from:int -> string -> int -> int
(** The byte at which a character begins, counted alike; the text's length when there are not that many. *)

val is_at : string -> string -> int -> bool

val index : string -> string -> from:int -> until:int -> int
(** Where a part begins that lies between the two bytes, or -1. *)
