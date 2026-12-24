(** What a condition leaves of the values that a key can have.

    {[
      match Query.Bounds.of_condition ~arrays:false (Lt (Bson.int 5)) with
      | Some (bounds, _) -> Query.Bounds.includes bounds (Bson.int 4) (* yes, but neither 5 nor "4" *)
      | None -> true
    ]} *)

(** The encoded values of one type, a part of them, or one alone. *)
type range = Point of string | Between of string * string option  (** up to and without the second, or to the end *)
(** @canonical Burrow_core.Query.Bounds.range *)

type t = range list
(** In their order, and apart. *)

val of_condition : ?collation:Collation.t -> arrays:bool -> Selector.condition -> (t * bool) option
(** Where some value of every document is that meets the condition, and whether each document with one there does. [arrays]: a
    document can have several values. [None] if an index with this collation does not help, as for the size of an array, or for a text that
    is compared by another collation. *)

val of_rank : int -> range
(** All values of one {!Bson.type_rank}. *)

val everything : t
val union : range list -> t
val intersect : t -> t -> t

val turned : t -> t
(** The same values in a key that goes down. *)

val points : t -> bool

val has_text : t -> bool
(** Whether a value there can be a text, or have one in it. *)

val includes : t -> Bson.t -> bool
val is_within : t -> t -> bool

val lo : range -> string
val hi : range -> string option
