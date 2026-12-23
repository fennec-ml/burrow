(** The preferred numbers that [$bucketAuto] rounds its bounds to, and that people like to read: 1, 2, 5, 10, 20.

    {[
      let round = Granularity.find "1-2-5" in
      round `Up (Bson.int 37) = Bson.float 50. && round `Down (Bson.int 37) = Bson.float 20.
    ]} *)

val find : string -> [ `Up | `Down ] -> Bson.t -> Bson.t
(** The next number of a series above a number that passes {!check}, or below: never the number itself, but zero stays zero. The
    series are [R5] to [R80], [E6] to [E192], [1-2-5] and [POWERSOF2].
    @raise Refused.Refused for a series that is none, and for infinity *)

val check : Bson.t -> unit
(** @raise Refused.Refused for what is no number from zero on *)
