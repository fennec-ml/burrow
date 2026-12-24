(** Sums of numbers as MongoDB makes them. What rounding takes from a double is kept and added again, so that ten times 0.1 is
    exactly 1, and a sum of integers is exact.

    {[
      let t = Query.Total.make () in
      List.iter (Query.Total.add t) prices;
      Query.Total.sum t
    ]} *)

type t

val make : unit -> t

val add : t -> Bson.t -> unit
(** For good. What is no number does not count. *)

val enter : t -> Bson.t -> unit
(** A number that can {!leave} again, as in a window that moves on. An infinity counts only as long as it is there. *)

val leave : t -> Bson.t -> unit

val count : t -> int

val is_whole : t -> bool
(** Whether all the numbers are ints and longs. *)

val sum : t -> Bson.t
(** Of the widest kind among the numbers: int, long, double, decimal. An int that outgrows it is a long, a long a double. *)

val double : t -> float
(** The same, less exact for large longs. *)

val average : t -> Bson.t
(** A double or a decimal; null without any number. *)

(** {2 Doubles alone} *)

type floats = { mutable sum : float; mutable lost : float; mutable plain : float }
(** A sum, what rounding took from it, and the same without that care, which knows infinities. *)

val floats : unit -> floats
val add_float : floats -> float -> unit
val float : floats -> float
val clear : floats -> unit

val given : floats -> ints:int -> longs:int -> doubles:int -> decimals:int -> exact:Decimal.t -> t
(** Of so many numbers of each kind that were added elsewhere in the same way, the decimals to one that is [exact]. *)
