(** Things in an order, to which others come and from which the oldest go: what is in a window that moves.

    {[
      let window = Sorted.make Bson.compare in
      List.iter (Sorted.add window) prices;
      Sorted.remove window (List.hd prices);
      Sorted.(get window (size window / 2)) (* the median of the others *)
    ]} *)

type 'a t

val make : ('a -> 'a -> int) -> 'a t
(** Of equals the one that came first goes first. So with an order in which all are equal, this is a queue. *)

val add : 'a t -> 'a -> unit
(** It is put into its place when the order is asked for, so that many at once cost no more than sorting them. *)

val remove : 'a t -> 'a -> unit
(** The first of those that are equal to it. There must be one. *)

val size : 'a t -> int
val get : 'a t -> int -> 'a
