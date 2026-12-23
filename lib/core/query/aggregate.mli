(** Pipelines.

    {[
      let by_city =
        Query.Aggregate.compile
          [ Bson.doc [ ("$match", Bson.doc [ ("active", Bson.bool true) ]) ]; Bson.doc [ ("$sortByCount", Bson.str "$city") ] ]
      in
      List.of_seq (Query.Aggregate.run by_city (List.to_seq people))
    ]}

    Documents flow through one at a time where the stages allow it, so a [$limit] ends the reading. *)

type t

type read = string -> Bson.t -> Bson.t Seq.t
(** The documents of another collection that match a selector, for [$lookup], [$graphLookup] and [$unionWith]. *)

val compile : ?vars:Expr.vars -> ?read:read -> ?pace:(unit -> unit) -> Bson.t list -> t
(** Every stage of MongoDB's that works on documents. Without [read] the other collections are empty.
    @param pace called for each document that a stage gives, by who wants to end what takes too long, or let others go on
    @raise Refused.Refused *)

val run : t -> Bson.t Seq.t -> Bson.t Seq.t
(** To be consumed once.
    @raise Refused.Refused while it is consumed, where MongoDB fails on a document *)

val update : ?vars:Expr.vars -> Bson.t list -> Bson.t -> Bson.t
(** An update given as a pipeline: only the stages that turn one document into one. *)

(** {2 For a storage engine} *)

type head = { selector : Bson.t; sort : Bson.t; skip : int; limit : int option; rest : Bson.t list }

val fields : Bson.t list -> string list option
(** The top-level fields that a pipeline reads; [None] for the whole document. *)

val split : Bson.t list -> head
(** The first stages as a find that an index can answer, and the rest. *)
