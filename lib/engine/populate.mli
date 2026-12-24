(** Filling in what documents refer to: one [$lookup] after the other by a field of theirs and one of the others, each perhaps with an [$unwind] of what
    it has found, with conditions and projections between them and behind them. If nobody asks for more than the bytes of what comes out, these are copied
    from where all the documents lie, and none of them is ever read. *)

type join = private {
  from : string;
  local : string;
  foreign : string;
  into : string;
  how : Joined.how;
  stages : Query.Aggregate.t list;  (** the same for a document that somebody has to look at *)
}

val at_once : int ref
(** How many bytes of documents are made at once: a megabyte, and less in tests. *)

type step = private Join of join | Match of Query.Matcher.t | Show of Query.Projection.t

val of_stages : Query.Aggregate.t -> step list option
(** [None] if they ask for something else. *)

val through :
  join -> By_value.t -> alone:(Bson.t list -> Raw.t list) -> joined:Joined.t -> run:(Query.Aggregate.t -> Bson.t list -> Bson.t list) ->
  Raw.t list Seq.t -> Raw.t list Seq.t
(** What becomes of these documents, bit by bit. Each batch is gone when the next one comes.
    @param alone those that have one of these values, by a query of its own
    @param joined the memory for it
    @param run how a stage is done otherwise *)

val shown : joined:Joined.t -> (Raw.t -> string) -> Raw.t list Seq.t -> Raw.t list Seq.t
(** What somebody else has made of each. *)
