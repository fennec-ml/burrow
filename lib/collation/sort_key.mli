(** Bytes that are in the order of the texts that they are made of. They are the same as those of ICU, Unicode's library that MongoDB
    asks, byte for byte: MongoDB shows them. *)

val make : Order.t -> Settings.t -> string -> string
(** The sort key of a text. Each level of strength is a part of it: letters, then accents, then small and capital ones.
    {[ Sort_key.make order { Settings.root with strength = 1 } "abc" = "\x29\x2b\x2d" ]} *)

val variable_below : Settings.t -> int
(** Below this primary weight are spaces and punctuation that do not count, 0 if they do. *)

val without_variable : Elements.t -> below:int -> Elements.t
(** What is left without them, and without the marks behind them. *)

val third : Settings.case_first -> int -> int
(** From the weights of an element what is written of them on the third level, in two bytes of which the second one can be 0. *)

val third_row : Settings.case_first -> int * int * int
(** Those that are the first of these three bytes are written as how many are in a row, with the bytes from the first to the second one if a
    smaller weight or none comes next, and from the third one down if a greater one does. *)
