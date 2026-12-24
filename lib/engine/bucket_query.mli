(** What is asked of the measurements of a time series, as questions to its buckets, for which the planner and the indexes are there.

    {[
      Bucket_query.maybe series (Query.Matcher.compile (Bson.doc [ ("sensor", Int 7); ("v", Bson.doc [ ("$gt", Int 30) ]) ]))
      (* {meta: 7, "control.max.v": {$not: {$lte: 30}}} *)
    ]} *)

open Query

(** What a field of a measurement is for the bucket. *)
type field =
  | Meta of string  (** the same field of its [meta], by this path *)
  | Time
  | Own of string  (** one that each measurement has for itself *)

val field : Kind.series -> string -> field

val is_measured : Kind.series -> string -> bool
(** Whether that is one of the measurements' own fields. *)

val maybe : Kind.series -> Matcher.t -> Matcher.t
(** Which buckets may have a measurement that matches: not all of these need to, and no others can. *)

val surely : Kind.series -> Matcher.t -> Matcher.t
(** Those of which all measurements match, as far as can be known without looking at them. *)

val order : Kind.series -> Sorter.t -> Sorter.t option
(** In which the buckets have to come, for their measurements to come in this one as soon as those of a few buckets are sorted. [None]
    if there is no such order. *)

val around : Kind.series -> Bson.t option -> int64 -> Matcher.t
(** Those with this meta that a measurement of this time could come into. *)

val told : Bson.t -> Bson.t
(** Of a value that one of these selectors names: the id of a bucket as the time that it begins with, and any other as it is. *)

val past : Kind.series -> int64 -> Matcher.t option -> Matcher.t
(** Those of which all measurements are before this time, and match. *)

val keys : Kind.series -> Key.spec -> Bson.t
(** Those of an index as a mongod has them for the buckets: of a field the least and the greatest. *)

val index : Kind.series -> Key.spec -> Key.spec
(** An index of the buckets for the one that was asked for: on [meta], on their beginning, and on each measured value in [data].
    @raise Refused.Refused (72) for one of texts, and (7246201) for one on [$**] but below [meta], which would be two *)
