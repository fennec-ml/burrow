(** What [$sum], [$push] and the others gather, one value at a time.

    {[
      let total = Query.Fold.sum () in
      List.iter total.add prices;
      total.result ()
    ]} *)

val missing : Bson.t
(** Stands for the absence of a value. Compare with [==]. *)

val or_null : Bson.t -> Bson.t
(** Null for {!missing}. *)

module Table : Hashtbl.S with type key = Bson.t

val put : string -> 'a -> (string * 'a) list -> (string * 'a) list
(** In the place of the field with this name, or behind the others. *)

val table : Bson.t list -> unit Table.t

val among : Bson.t list -> Bson.t -> bool
(** Whether a value is one of these, however many they are and however many are asked for. *)

type t = { add : Bson.t -> unit; result : unit -> Bson.t  (** of all so far; more can be added after it *) }

val sum : unit -> t
val average : unit -> t
val min : ?collation:Collation.t -> unit -> t
val max : ?collation:Collation.t -> unit -> t
val deviation : sample:bool -> unit -> t
val last : unit -> t
val count : unit -> t

val push : unit -> t
(** All that are there, in an array.

    @raise Refused.Refused (146) if that would be {!too_large} *)

val add_to_set : ?collation:Collation.t -> unit -> t
val concat : unit -> t
val union : ?collation:Collation.t -> unit -> t
val merge : unit -> t
val first_n : int -> unit -> t
val last_n : int -> unit -> t
val min_n : ?collation:Collation.t -> int -> unit -> t
val max_n : ?collation:Collation.t -> int -> unit -> t

val percentiles : float list -> (Bson.t list -> Bson.t) -> unit -> t
(** The result is made from the value at each percentile. *)

(** {2 Parts of these} *)

val nothing : Bson.t -> bool
(** Null or {!missing}. *)

val seen : Collation.t option -> Bson.t -> Bson.t
(** {!Collation.value}, and {!missing} as it is. *)

val elements : string -> (Bson.t -> unit) -> Bson.t -> unit
(** The elements of an array for the operator of this name, which takes nothing else. *)

val too_large : unit -> 'a
(** Refuses with 146: an array that a group gathers can have 100 MB, as in MongoDB. *)

val is_share : float -> bool
(** From 0 to 1. NaN is let through as in MongoDB, and finds the smallest. *)

val compare_numbers : float -> float -> int
(** Their order for that. Of the two zeros the negative one comes first. *)

val at_percentiles : float list -> (Bson.t list -> Bson.t) -> int -> (int -> float) -> Bson.t
(** From so many numbers in order. *)
