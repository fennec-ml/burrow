(** Which changes of a collection an observer of a query hears of, and as what. Shared by the collections in memory and those on
    disk: they say what was written, and this says what that means for the query. *)

type query = {
  selector : Query.Matcher.t;
  order : Query.Sorter.t;
  skip : int;
  limit : int;  (** 0 for none *)
  projection : Query.Projection.t;
}

val query : ?vars:Query.Expr.vars -> Backend.query -> query
(** @raise Query.Refused.Refused *)

val wanted : query -> int
(** How many of the documents in order it needs to know at most, [max_int] for all. *)

val project : query -> Bson.t -> Bson.t

type t

val create :
  query ->
  window:(unit -> Bson.t list) ->
  added:(string -> Bson.t -> unit) ->
  changed:(string -> Bson.t -> string list -> unit) ->
  removed:(string -> unit) ->
  t
(** [window] reads the documents of the query as they are now, without the projection. It is only asked where one document can
    push out another or let it in, that is with [skip] or [limit]. *)

val start : t -> Bson.t list -> unit
(** The documents of the query to begin with: all are [added]. *)

val change : t -> before:Bson.t option -> after:Bson.t option -> unit
(** One document was written. Costs one or two tests of the selector where it does not concern the query. *)

(** {2 For who does not know how a document was}

    As with the change streams of a server. The observer then remembers everything it was told, and begins with {!show}. *)

val show : t -> Bson.t list -> unit
(** The documents of the query as they are now, all of them: it is told what is new to it, changed or gone. *)

val follow : t -> string -> Bson.t option -> bool
(** One document as it is now, by its id. [true] if it may have moved the window, which then has to be read and {!show}n. *)
