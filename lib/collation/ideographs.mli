(** The Chinese characters in the order that they have where a language does not say another one: that of a dictionary by radicals
    and strokes.
    {[ Ideographs.rank 0x4e00 = 0 (* one stroke, the first of all *) ]} *)

val among : int -> bool
(** Whether this character is one of them. *)

val blocks : int array
(** They come in blocks of characters that follow each other. The first one of each. *)

val rank : int -> int
(** How many come before it. *)

val primary : int -> int
(** The primary weight of one with this rank, see {!Elements}. *)
