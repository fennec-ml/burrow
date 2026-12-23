(** Of several things the first, again and again, while they go and others come in their place.
    {[
      let heap = Heap.make Int.compare [| 5; 3; 9 |] in
      Heap.replace heap 7;
      Heap.first heap = Some 5
    ]} *)

type 'a t

val make : ('a -> 'a -> int) -> 'a array -> 'a t
(** The array is used for it. *)

val first : 'a t -> 'a option

val replace : 'a t -> 'a -> unit
(** The first one, by another. *)

val drop : 'a t -> unit
(** The first one, which there has to be. *)
