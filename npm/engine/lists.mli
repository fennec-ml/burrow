(** Collections and the lists that follow them: what a query finds, in its order, and every change to it by its place in the list.

    A change to the collection costs a list a test of its selector, and a search in the list if it is about it. With [limit] or
    [skip] the list reads the collection again, once for each write that can have moved its window. *)

type t
(** A collection. *)

val create : unit -> t

val data : t -> Minimongo.t
(** To read. *)

val write : t -> (Minimongo.t -> 'a) -> 'a
(** With {!let_know} at the end. *)

val let_know : t -> unit
(** Tells the lists what was written since the last time, except in a transaction and when a listener writes: then it is their
    turn after that. *)

(** {2 Lists} *)

type row = { doc : Bson.t; shown : Bson.t  (** what the projection leaves of it *) }

type listener = {
  added : row -> int -> before:row option -> unit;  (** in this place, which is before that row *)
  changed : row -> was:row -> int -> unit;  (** where it was *)
  moved : row -> int -> int -> before:row option -> unit;  (** from there, and to where it is once it is taken out *)
  removed : row -> int -> unit;
  settled : unit -> unit;  (** that was all for now *)
}

type list_

val follow : t -> Minimongo.cursor -> listener -> list_
(** First the listener hears of all rows, one after the other, and if it fails then so does this. From then on it hears of what
    changes, and if it fails there, the page hears of that and not who writes. *)

val stop : t -> list_ -> unit

(** {2 Transactions} *)

type transaction

val start : t -> transaction

val commit : t -> transaction -> unit
(** The lists hear of it all when the outermost one is over. *)

val roll_back : t -> transaction -> unit
(** They never hear of it. *)
