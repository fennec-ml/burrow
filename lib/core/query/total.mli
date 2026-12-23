(** Sums of numbers as MongoDB makes them. What rounding takes from a double is kept and added again, so that ten times 0.1 is
    exactly 1, and a sum of integers is exact.

    {[
      let t = Query.Total.make () in
      List.iter (Query.Total.add t) prices;
      Query.Total.sum t
    ]} *)

type t

type floats = { mutable sum : float; mutable lost : float; mutable plain : float }
(** A sum, what rounding took from it, and the same without that care, which knows infinities. *)

val make : unit -> t

val given : floats -> ints:int -> longs:int -> doubles:int -> t
(** Of so many numbers that were added elsewhere in the same way. *)

val add : t -> Bson.t -> unit
(** What is no number does not count. *)

val remove : t -> Bson.t -> unit
(** Takes away a number that was added. An infinity or a NaN never goes away again. *)

val count : t -> int

val sum : t -> Bson.t
(** Of the widest kind among the numbers: int, long, double, decimal. An int that outgrows it is a long, a long a double. *)

val average : t -> Bson.t
(** A double or a decimal; null without any number. *)
