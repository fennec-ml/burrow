(** Updates: [{$set: …}] and the other operators, a whole new document, or a pipeline.

    {[
      let rename = Query.Modifier.compile (Bson.doc [ ("$set", Bson.doc [ ("name", Bson.str "Ada") ]) ]) in
      Query.Modifier.apply rename person
    ]}

    [$], [$[]] and [$[x]] work as in MongoDB, and so do its refusals: two operators on one path, [$inc] of a string, a changed
    [_id]. *)

type t
(** @canonical Burrow_core.Query.Modifier.t *)

val compile : ?vars:Vars.t -> ?filters:Bson.t list -> ?verbatim:bool -> Bson.t -> t
(** [filters] are the [arrayFilters]. Variables are for a pipeline, and with ["NOW"] among them [$currentDate] is that too. The collation is
    for all that compares.
    With [verbatim] empty timestamps in a whole new document stay, and do not become the time of this moment.
    @raise Refused.Refused *)

val plain : ?vars:Vars.t -> ?filters:Bson.t list -> ?verbatim:bool -> Bson.t -> t
(** The same with as much of {!Vocabulary} as is there, and without pipelines unless somebody has asked for them. *)

val whole : unit -> unit
(** {!Vocabulary.whole}, and pipelines. *)

val replace : ?verbatim:bool -> Bson.t -> t
(** By this document, whatever its names are. {!compile} takes one that begins with a dollar for an operator. *)

val positional : t -> bool
(** Whether {!apply} needs the [position]. *)

val apply : ?position:int -> t -> Bson.t -> Bson.t
(** The very same document, by [==], when nothing changes.
    @param position the array element that [$] stands for; see {!Matcher.position}
    @raise Refused.Refused *)

val delta : ?position:int -> t -> before:Bson.t -> after:Bson.t -> Delta.t option
(** What {!apply} did, given its document, its [position] and its result; [None] if that is a new document. *)

val check_upsert : Matcher.t -> unit
(** Refuses [$expr] in the selector of an upsert, whether there will be a match or not.
    @raise Refused.Refused *)

val check_many : t -> unit
(** Refuses a whole document for all that match, as all of them would lose what they have: mostly a [$set] was forgotten.
    @raise Refused.Refused (9) *)

val insert : t -> Matcher.t -> Bson.t
(** The document of an upsert that matched nothing: what the selector says of it, updated, with [$setOnInsert]. *)
