(** [$geoNear]: the documents from near to far, each with how far it is, and with the place that is meant.

    It is made of three stages, so that everything that holds for others holds for it: one that finds what is near, which who has the
    documents can do through an index ([Pipeline.kind]), one for its [query], to which come the conditions of a [$match] behind it, and one
    that tells the distance, which a [$limit] goes before.

    {[
      let near = Bson.doc [ ("near", here); ("key", Bson.str "place"); ("distanceField", Bson.str "far"); ("query", cafes) ] in
      Pipeline.arrange (Query.Nearby.stages ~vars:Query.Vars.none ~wanted:[] ~indexes:(Fun.const []) near @ [ first 20 ])
    ]} *)

val stages : vars:Vars.t -> wanted:string list -> indexes:(Pipeline.host -> Key.spec list) -> Bson.t -> Pipeline.t
(** Without a [key] the only one of the [indexes] that is for places tells where these are; that is asked when the stages are run. Beside the documents lies
    what is [wanted], see {!Scored.given}.
    @raise Refused.Refused *)

val check_place : behind:bool -> Pipeline.t -> unit
(** Of stages that are arranged, for one behind an empty [$match] is the first of those that do something.
    @param behind something else than a collection comes before all of them
    @raise Refused.Refused for one behind other stages, where there is no index any more *)

val not_first : unit -> 'a
(** @raise Refused.Refused *)

val check_measurements : is_measured:(string -> bool) -> Bson.t -> unit
(** Of a time series MongoDB takes only some of the options.
    @param is_measured whether that is a path to a value that was measured
    @raise Refused.Refused *)

val no_collection : string -> 'a
(** @raise Refused.Refused for one over a collection that is not there *)
