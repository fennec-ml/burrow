(** What an index on a measured field has of a bucket: all that it would have of its measurements if each was a document by itself, with the [_id] and the [meta] of
    the bucket and its own fields in [data].

    {v {_id: …, meta: {sensor: 7}, data: {v: 20.5}} v}

    So a bucket is found by each value that is in it, and has as many entries as there are different ones. *)

open Query

val is_one : Key.spec -> bool
(** Whether an index of the buckets of a time series is on a measured field. *)

val arrays : Key.spec -> int list
(** To a query the measurements are an array that the bucket has in [data]: see {!Catalog.index}. *)

val check_places : Key.spec -> Bson.t -> unit
(** @raise Refused.Refused if one of the fields of a measurement has no point where the index looks for one *)

type t
(** Measurements of one bucket. *)

val of_bucket : Key.spec -> Bson.t -> t
(** All that are in it, with the fields that this index asks for. *)

val of_new : id:Bson.t -> Bson.t option -> Bucket.measurement list -> t
(** These, which come into the bucket with this id and this meta. *)

val count : t -> int

val entries : Key.spec -> t -> Index.entries
(** @raise Refused.Refused as {!check_places} does *)

val take : Burrow_raw.Filling.t -> Key.spec -> id:string -> t -> bool
(** Puts them with those that wait there already. [false] if C cannot decide what they are: see {!Burrow_raw.Filling.take_new}. *)
