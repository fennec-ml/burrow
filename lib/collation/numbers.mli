(** Numbers in a text that are sorted by what they are worth: ["a9"] before ["a10"]. *)

val add : ?from:int -> Elements.t -> string -> unit
(** The elements of a number, from this digit on, which can have any length.
    {[ Numbers.add out "10" ]} *)
