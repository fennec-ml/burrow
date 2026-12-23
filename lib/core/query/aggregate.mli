(** Pipelines.

    {[
      let by_city =
        Query.Aggregate.compile
          [ Bson.doc [ ("$match", Bson.doc [ ("active", Bson.bool true) ]) ]; Bson.doc [ ("$sortByCount", Bson.str "$city") ] ]
      in
      Query.Aggregate.run by_city (List.to_seq people)
    ]}

    Every stage of MongoDB's that works on documents is here. They flow through one at a time where a stage allows it, so that
    nothing holds all of them that need not, and a [$limit] ends the reading. *)

type t

val compile : ?vars:Expr.vars -> ?indexes:Key.spec list -> Bson.t list -> t
(** Reads all the stages, checks that each stands where it may, and arranges them as {!Pipeline.arrange} says.
    @param indexes those of the collection, one of which tells [$geoNear] the field
    @raise Refused.Refused *)

val run :
  ?most:int ->
  ?pace:(unit -> unit) ->
  ?read:(?only:string list -> string -> Bson.t -> Bson.t Seq.t) ->
  ?indexes:(string -> Key.spec list) ->
  ?at_once:(string -> field:string -> int) ->
  ?into:Output.writing ->
  t -> Bson.t Seq.t -> Bson.t list
(** All that comes out, but for what {!output} says of it.
    @param most see {!Flow.run}
    @param pace called for each document that a stage gives, by who wants to end what takes too long, or let others go on
    @param read the documents of another collection that match a selector, for [$lookup] and its like; without it there are none.
      If it has a [$near] they come from near to far. Fields that are not among [only] may be missing
    @param indexes those of another collection, for a [$geoNear] in a [$lookup]
    @param at_once with how many values of a field another collection is best asked for its documents, 4096 unless given: with some
      hundred if an index leads to them, so that these stay young, and with thousands if it looks at all of its own each time
    @param into takes what comes out, one document after the other, so that nothing is in the list
    @raise Refused.Refused where MongoDB fails on a document *)

val documents : ?vars:Expr.vars -> Bson.t -> Bson.t Seq.t
(** What [$documents] gives, which stands in the place of a collection: the stages after it are {!run} over them.
    @raise Refused.Refused if that is not an array of documents *)

val output : t -> Output.t option
(** Of a last stage [$out] or [$merge]. *)

(** {2 For a storage engine} *)

type find = Pipeline.find = { selector : Bson.t; sort : Bson.t; skip : int; limit : int option }

val split : t -> find * t
(** The first stages as a find that an index can answer, and the others. *)

val counting : t -> ((int -> Bson.t list) * t) option
(** If the first stage asks for no more than how many documents there are: what it makes of their number, and the stages behind it. *)

val of_find : ?sort:Bson.t -> ?skip:int -> ?limit:int -> ?fields:Bson.t -> Bson.t -> Bson.t list
(** The stages that do the same as a find with this selector. An order as [{$natural: 1}] is none that a stage could make. *)

val scored : t -> bool
(** Whether it begins with a [$text], and something in it asks for the score: then the documents are to come to {!run} with it, see {!Scored}. *)

val is_empty : t -> bool
(** Whether documents come out as they go in. *)

val is_near : t -> bool
(** Whether it begins with a [$geoNear]. *)

val fields : t -> string list option
(** The top-level fields that it asks for; [None] for the whole document. *)

val grouping : t -> (Grouping.t * t) option
(** If it begins with a [$group] that can be done where the documents lie: that, and the stages after it. *)

val counted : t -> (Bson.t * int ref) list * t
(** The same, and its stages as they were arranged, each with how many documents came to it. *)

val goes_one_by_one : t -> bool
(** Whether each document goes its own way, so that some of them can go through now and others later. *)
