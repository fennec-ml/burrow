(** A bucket of a time series as a [mongod] has it, which MongoDB's tools copy with the option [rawData]. Each field has a column there,
    with its values by their places:

    {v {_id: ObjectId, control: {version: 1, min: {t: …, v: 20.5}, max: {t: …, v: 21}}, meta: 7, data: {t: {"0": …, "1": …}, v: {"0": 21, "1": 20.5}}} v}

    {[
      List.concat_map (fun raw -> (Raw_bucket.read series raw).measurements) (Raw_bucket.made series ~id meta measurements)
    ]} *)

val made : Kind.series -> ?collation:Query.Collation.t -> id:Bson.t -> Bson.t option -> Bson.t list -> Bson.t list
(** The measurements of the {!Bucket} with this id and this meta. They are in several where a [mongod] would not have them together: if they
    are large, or a field has values of different types. The ids of these are always the same ones. *)

type t = { id : Bson.t;  (** that of a {!Bucket} *) meta : Bson.t option; measurements : Bson.t list  (** without the meta *) }

val read : Kind.series -> Bson.t -> t
(** Also of one that a [mongod] has compressed, as it does with its own.
    @raise Query.Refused.Refused (121) if it is no such bucket *)
