(** Text as bytes in UTF-8, and its characters: the code points.

    {[
      Text.points "Köln" 5 = 4 && Text.size "Köln".[1] = 2 && Text.index "Köln" "ln" ~from:0 ~until:5 = 3
    ]} *)

val has : string -> char -> bool
(** Whether this byte is in it. {!String.contains} says the same by an exception, which is slow in JavaScript. *)

val is_lead : char -> bool
(** Whether a character begins with this byte. *)

val size : char -> int
(** The bytes of a character, as its first one tells; 0 for one that no character begins with. MongoDB goes by it also in a text that is
    no UTF-8, where it can lead beyond the end. *)

val is_ascii : string -> bool

val is_valid : string -> bool
(** Whether it is UTF-8. *)

val broken : int -> string -> 'a
(** What the operator named second says if it is not. *)

val next : string -> int -> int
(** Where the character after the one at a byte begins. *)

val points : ?from:int -> string -> int -> int
(** The number of characters before a byte, counted from the beginning or from another one. *)

val is_at : string -> string -> int -> bool

val index : string -> string -> from:int -> until:int -> int
(** Where a part begins that lies between the two bytes, or -1. *)
