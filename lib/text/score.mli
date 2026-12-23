(** How well a document answers a [$text], as MongoDB computes it down to the last bit.

    Each string of the document that has a word is worth more the more often it is there, the greater a part of the string it is, and by a tenth if it is all
    of the string.
    {[
      let strings = [| { Score.weight = 0; length = 2; whole = false }; { weight = 1; length = 1; whole = true } |] in
      Score.of_places [| 1.; 10. |] strings [ (0, 1); (1, 1) ] = 0.75 +. 11.
    ]} *)

type string_ = {
  weight : int;  (** the place of what it counts among the weights of the index *)
  length : int;  (** how many words it has, without those that its language leaves out *)
  whole : bool;  (** it is nothing but one stem *)
}

val of_places : float array -> string_ array -> Postings.places -> float
(** What a word adds that is in these strings of a document. *)

val longest : string_ array -> int
(** The place of the longest string, or of the first of the longest. *)

val places : string_ array -> Postings.places -> Postings.places
(** Those of a posting, written out. *)
