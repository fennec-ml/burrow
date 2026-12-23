(** Updates: [{$set: …}] and the other operators, a whole new document, or a pipeline.

    {[
      let rename = Query.Modifier.compile (Bson.doc [ ("$set", Bson.doc [ ("name", Bson.str "Ada") ]) ]) in
      Query.Modifier.apply rename person
    ]}

    [$], [$[]] and [$[x]] work as in MongoDB, and so do its refusals: two operators on one path, [$inc] of a string, a changed
    [_id]. *)

type t

val compile : ?vars:Expr.vars -> ?filters:Bson.t list -> Bson.t -> t
(** [filters] are the [arrayFilters]. [vars] are for a pipeline, and with ["NOW"] among them [$currentDate] is that too.
    @raise Refused.Refused *)

val positional : t -> bool
(** Whether {!apply} needs the [position]. *)

val apply : ?position:int -> t -> Bson.t -> Bson.t
(** The very same document, by [==], when nothing changes.
    @param position the array element that [$] stands for; see {!Matcher.position}
    @raise Refused.Refused *)

val check_upsert : Matcher.t -> unit
(** Refuses [$expr] in the selector of an upsert, whether there will be a match or not.
    @raise Refused.Refused *)

val insert : t -> Matcher.t -> Bson.t
(** The document of an upsert that matched nothing: what the selector says of it, updated, with [$setOnInsert]. *)
