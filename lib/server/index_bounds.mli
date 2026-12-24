(** Which values of an index a query reads, as MongoDB writes it.

    {[
      Index_bounds.(shown (of_scan (places spec selector) spec scan))
      (* { city: [ "[\"Bonn\", \"Bonn\"]" ], age: [ "(18, inf]" ] } *)
    ]}

    An index has the values as bytes from which nobody can tell what they were. But a search begins and ends at values that the
    selector names, or where all values of a kind do, so these are compared with them. An index with a collation has sort keys instead of
    texts, and MongoDB shows those: [CollationKey(0x290105)].

    Behind the values of an entry is the [_id] of its document. What is asked of that is known here, too, and not shown: no index of a mongod has it. *)

open Burrow

type t

type places

val places : ?told:(Bson.t -> Bson.t) -> Query.Key.spec -> Query.Matcher.t -> places
(** Where the values that a selector names lie among the keys of an index. That is the same for all scans of it, and there can be thousands of both.

    @param told what a value is shown as *)

val of_scan : places -> Query.Key.spec -> 'i Query.Plan.scan -> t

val none : t

val whole : Query.Key.spec -> t
(** Of an index that is read from its beginning to its end. *)

val narrows : t -> string -> bool
(** Whether not all values of this field are read. *)

val hides : t -> string -> bool
(** Whether this is the [_id] behind the values, and not one of them. *)

val same : string -> t -> t -> bool
(** Whether they read the same values of this field. *)

val is_plain : t -> bool
(** Whether they say it all as they are shown: nothing is asked of the [_id], and no more than one field has several intervals, of which the others could
    belong to some only. *)

type end_ = Bson.t * bool
(** A value, and whether it belongs to what is read. *)

val ends : t -> (string * end_ * end_) list
(** The first and the last value of each field. *)

val shown : t -> Bson.t
