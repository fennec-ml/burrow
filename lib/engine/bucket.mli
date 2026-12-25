(** Measurements of a time series that have the same meta and nearly the same time, kept together as one document:

    {v {_id, control: {count: 2, min: {t: …, v: 20.5}, max: {t: …, v: 21}}, meta: {sensor: 7}, data: …} v}

    [data] has them as {!Burrow_raw.Columns}. Many of them take a few bytes each there, and are read and written as one record. The
    [_id] begins with the time from which on the measurements are, so that buckets lie in the order of time.

    {[
      let bucket = Bucket.begun ~id:(Bucket.new_id (Bucket.rounded series time)) meta in
      let bucket, others = Bucket.fill series bucket measurements in
      Codec.encode (Bucket.document bucket)
    ]} *)

type measurement = private {
  time : int64;
  fields : (string * Bson.t) list;  (** without the meta, and the time is the first *)
  encoded : string;  (** the fields as a document *)
}

val measurement : Kind.series -> Bson.t -> measurement
(** @raise Query.Refused.Refused (2) if it has no time *)

val by_name : Bson.t -> Bson.t
(** With the fields of all its objects by their names: what says the same is the same, in whatever order it says it. *)

val meta_of : Kind.series -> Bson.t -> Bson.t option
(** What the document says of where it was measured, {!by_name}. *)

type range = private { mutable least : Bson.t; mutable greatest : Bson.t; mutable row : int  (** the last that had the field *) }

type t = {
  id : Bson.t;
  meta : Bson.t option;
  count : int;
  ranges : (string * range) list;
      (** of each field, but for the meta. Both are null if some of its values cannot be compared with the others: only numbers, dates and
          ids of the same kind can. *)
  columns : string;
}

val can_be_compared : Bson.t -> bool

val begun : id:Bson.t -> Bson.t option -> t
(** One with this meta, that has no measurements yet. *)

val add : t -> measurement list -> t
(** @raise Query.Refused.Refused (12602102) if a field is there twice *)

val takes : Kind.series -> t -> measurement -> bool
(** Whether there is room for this one, and its time is one of the bucket's. *)

val fill : Kind.series -> t -> measurement list -> t * measurement list
(** With the first of them, as long as it {!takes} them, and the others. *)

(** {2 Its time} *)

val rounded : Kind.series -> int64 -> int64
(** When a bucket begins that is for a measurement of this time. *)

val span : Kind.series -> int64
(** Between the beginning of a bucket and its last measurement there are less than so many milliseconds. *)

val new_id : int64 -> Bson.t
(** For one that begins then. *)

val first_id : int64 -> Bson.t
(** No bucket that begins then has a smaller one. *)

val id_with : int64 -> int64 -> Bson.t
(** Of one that begins then, and by this it differs from others that do. *)

val time_of : Bson.t -> int64
(** When the bucket with this id begins. *)

val own_of : Bson.t -> int64
(** By what it differs from others. *)

val earlier : int64 -> int64 -> int64
val later : int64 -> int64 -> int64
(** So many milliseconds, and no further than there are numbers. *)

(** {2 As a document} *)

val document : t -> Bson.t
val of_document : Bson.t -> t

val count_in : Bson.t -> int
(** Of the document, or of its [control] alone. *)

val packed : Kind.series -> rows:int -> Burrow_raw.Columns.packed
(** How the measurements lie in it. *)

val for_calculating :
  Kind.series -> ?maybe:Query.Selector.test -> ?surely:Query.Selector.test -> ?only:string list -> unit -> Burrow_raw.Buckets.t
(** The same for whoever calculates with them. *)

(** {2 In the log} *)

val rows : Bson.t option -> measurement list -> Bson.t
(** Measurements that have come into a bucket with this meta. *)

val with_rows : Kind.series -> Bson.t -> Bson.t option -> Bson.t -> t * measurement list
(** The bucket with this id, as its document was before if it was there, with these {!rows}, and what they are. *)
