(** How well a document answers a [$text], as MongoDB computes it down to the last bit.

    Each string of the document that has a word is worth more the more often it is there, the greater a part of the string it is, and by a tenth if it is all
    of the string.
    {[
      let strings = Score.(strings [| string_ ~weight:0 ~length:2 ~whole:false; string_ ~weight:1 ~length:1 ~whole:true |]) in
      Score.of_places [| 1.; 10. |] strings { longest = 1; others = [ (1, 1) ] } = 0.75 +. 11.
    ]} *)

type string_ = private int
(** What counts of a string. *)

val string_ : weight:int -> length:int -> whole:bool -> string_
(** @param weight the place of what it counts among the weights of the index
    @param length how many words it has, without those that its language leaves out
    @param whole it is nothing but one stem *)

val weight : string_ -> int
val length : string_ -> int
val is_whole : string_ -> bool

(** Those of a document, in order. *)
type strings = private { each : string_ array; longest : int  (** the place of the longest, or of the first of the longest *) }

val strings : string_ array -> strings

val of_string : float array -> string_ -> int -> float
(** What a word adds that is so many times in this string, with these weights, and in no other. *)

val of_places : float array -> strings -> Postings.places -> float
(** What one adds that is in several strings of a document. *)
