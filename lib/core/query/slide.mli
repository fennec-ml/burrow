(** What {!Fold} gathers, for a window that moves on: what leaves it is taken away again, in the order in which it came.

    {[
      let window = Slide.sum () in
      List.iter window.add prices;
      window.remove (List.hd prices);
      window.result ()
    ]}

    Sums are kept running, as MongoDB keeps them, and not made anew: 0.1 + 0.2 + 0.3 - 0.1 - 0.2 is what is left of rounding too. *)

type t = { add : Bson.t -> unit; remove : Bson.t -> unit; result : unit -> Bson.t }

val of_fold : (unit -> Fold.t) -> unit -> t
(** For windows that nothing leaves. *)

val sum : unit -> t
val average : unit -> t
val count : unit -> t
val deviation : sample:bool -> unit -> t

val covariance : sample:bool -> unit -> t
(** Of arrays of two numbers; what is none of these does not count. *)

(** {2 The ends of an order} *)

val min : ?collation:Collation.t -> unit -> t
val max : ?collation:Collation.t -> unit -> t
val min_n : ?collation:Collation.t -> int -> unit -> t
val max_n : ?collation:Collation.t -> int -> unit -> t
val add_to_set : ?collation:Collation.t -> unit -> t
val union : ?collation:Collation.t -> unit -> t
val percentiles : float list -> (Bson.t list -> Bson.t) -> unit -> t

val first : ?compare:(Bson.t -> Bson.t -> int) -> int -> (Bson.t -> Bson.t) -> unit -> t
(** The first so many, or fewer, and what a function makes of them. Without [compare] they are in the order in which they came. *)

val last : ?compare:(Bson.t -> Bson.t -> int) -> int -> (Bson.t -> Bson.t) -> unit -> t

val push : unit -> t
val concat : unit -> t

(** {2 Curves}

    Both take points, as arrays of an x and a y. The results are for a change of x by [unit]. *)

val derivative : unit:Bson.t option -> unit -> t
val integral : unit:Bson.t option -> unit -> t
