(** A column of a bucket that a [mongod] has compressed, a [Binary] of subtype 7. It has a value now and then, and between these only by how
    much each differs from the one before it, in blocks of eight bytes. What is an object is taken apart, with such numbers for each of its fields.
    This was found out by asking a [mongod] for the same measurements with and without [rawData].

    {[
      let values = Raw_column.read ~most:1000 data in
      List.nth values 2 = Some (Bson.Float 20.5)
    ]} *)

exception Unknown
(** Nothing that a [mongod] writes, as far as that is known. *)

val read : most:int -> string -> Bson.t option list
(** The values of all measurements, one after the other, and [None] where one does not have the field.
    @raise Unknown also if there are more than [most] *)
