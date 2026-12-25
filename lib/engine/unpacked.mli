(** The measurements of a time series that a query asks for, out of its buckets.

    {[
      let asked = Unpacked.ask series q in
      Unpacked.batches w asked (Reader.found w c (Unpacked.of_buckets asked))
    ]} *)

type t

val ask : Kind.series -> Observer.query -> t
(** @raise Query.Refused.Refused for a [$near], as MongoDB does *)

val of_buckets : t -> Observer.query
(** Finds the buckets that may have some of them. *)

val is_sorted : Observer.query -> bool
val all : ?order:Query.Sorter.t -> Query.Matcher.t -> Observer.query
(** All documents that match, whole. *)

val both : string list option -> string list option -> string list option
(** The fields that one of two asks for; [None] is all of them. *)

val is_sure : t -> Raw.t -> bool
(** Whether all measurements in this bucket match. *)

val documents : _ Catalog.work -> Kind.series -> Raw.t -> Bson.t list
(** All that are in this bucket. *)

val raw : _ Catalog.work -> Kind.series -> ?collation:Query.Collation.t -> Raw.t -> Bson.t list
(** The same as a [mongod] has them, see {!Raw_bucket}. *)

val batches : _ Catalog.work -> t -> ?only:string list -> Raw.t list Seq.t -> Raw.t list Seq.t
(** Of these buckets all that match, with these of their fields, in no order. Each batch is gone when the next one comes. *)

val for_calculating : t -> ?only:string list -> unit -> Buckets.t
(** For a calculation that has the selector of the query as its test, and to which the buckets come.
    @param only these fields has a measurement that it asks OCaml about, and those of the selector *)

val count : _ Catalog.work -> t -> most:int -> Raw.t list Seq.t -> int
(** How many match, and no further than [most]. *)

(** {2 In parts} *)

type 'place rest
(** What has not been taken yet. ['place] is where the next bucket is found. *)

val beginning : Observer.query -> 'place rest

val held : 'place rest -> int
(** The bytes that this takes in memory, more or less. *)

type 'place source = { read : 'a. 'place option -> most:int -> (Raw.t -> 'a) -> 'a list * 'place option }
(** Reads the next buckets behind a place, at least one if there are any, and says where to go on. *)

val next :
  _ Catalog.work -> t -> ?most:int -> ?only:string list -> source:'place source -> document:(Raw.t -> string) -> from:'place rest -> docs:int ->
  bytes:int -> unit -> string list * 'place rest option
(** The next measurements in the order of the query and within its limits, as [document] makes them: so many, or fewer if they have more
    bytes, but one at least if there is one.
    @raise Query.Refused.Refused (292) if there are more than [most] in all *)
