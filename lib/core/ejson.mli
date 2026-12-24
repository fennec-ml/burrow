(** MongoDB's extended JSON: BSON as text, with nothing lost.

    {[
      let ada = Bson.(doc [ ("n", int 42); ("at", date 1700000000000L) ]) in
      Ejson.of_string (Ejson.to_string ada) = ada
    ]} *)

val to_string : Bson.t -> string
(** The canonical form, which says the type of every number: [{"n":{"$numberInt":"42"}}]. *)

val to_relaxed_string : Bson.t -> string
(** The relaxed form, for an API that people and other programs read: [{"n":42,"at":{"$date":"2023-11-14T22:13:20Z"}}]. What JSON's
    numbers cannot hold exactly stays canonical. *)

val of_string : string -> Bson.t
(** Reads both, and what MongoDB's tools wrote before: [{"$regex":"^a","$options":"i"}], [{"$binary":"AAEC","$type":"00"}] and
    [{"$date":1700000000000}], which is Meteor's, too.
    @raise Json.Parse_error also if one of the names stands there and what belongs to it does not, as in [{"$numberInt":"five"}] *)

val of_string_opt : string -> Bson.t option

val list_of_string : string -> Bson.t list
(** An array of documents, or one document: [list_of_string {|[{"$sort": {"n": -1}}, {"$limit": 3}]|}] is a pipeline. *)

val to_json : Bson.t -> Json.t
val to_relaxed_json : Bson.t -> Json.t
val of_json : Json.t -> Bson.t
