(** Many things in order, of which mostly only the first are wanted: that is faster than sorting them all.
    {[
      List.of_seq (Seq.take 2 (Ranking.in_order Int.compare [| 5; 3; 9; 1 |])) = [ 1; 3 ]
    ]} *)

val in_order : ('a -> 'a -> int) -> 'a array -> 'a Seq.t
(** The array is used for it, and so is the sequence: once. *)

(** {2 One by one} *)

type 'a heap

val heap : ('a -> 'a -> int) -> 'a array -> 'a heap
(** The array is used for it. *)

val first : 'a heap -> 'a option

val replace : 'a heap -> 'a -> unit
(** The first one, by another. *)

val drop : 'a heap -> unit
(** The first one, which there has to be. *)
