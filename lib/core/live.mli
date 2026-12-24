(** The live queries of one collection, wherever it is.

    Whoever holds the collection says what was written, in order, into the {!fan}. This finds the queries that are concerned
    ({!Routes}), works out once for each what the change means for it ({!Observer}), and tells those that observe it. Queries that
    are the same are one, however many observe them.

    {[
      let live = Live.create () in
      let stop = Live.observe live query ~read (Observer.by_fields ~added ~changed ~removed) in
      Fanout.publish (Live.fan live) (Written (7, [ Live.written ~before:old ~after:doc () ]));
      stop ()
    ]} *)

type t

type written = {
  id : Bson.t;
  place : int;  (** as for [Observer.row] *)
  is_new : bool;  (** no document had this [id] *)
  before : Bson.t option;  (** as it was. [None] also if that is not known *)
  after : Bson.t option;  (** [None] if it is gone *)
}

val written : ?place:int -> ?before:Bson.t -> ?after:Bson.t -> unit -> written
(** Of a document, as it was and as it is. *)

type news =
  | Written of int * written list
      (** The number of a commit, or its time, and what it has written, in order. Who observes is told of all that at once, and only of
          what came of it. If not all of it is known yet, the rest can follow under the same number. *)
  | Again of int  (** What happened up to then is not known. Only those hear of it whose query is kept: with [remember] that is all of them. *)

val create : ?remember:bool -> ?each:((unit -> unit) list -> unit) -> ?failed:(exn -> bool) -> unit -> t
(** With [remember], [before] is not known and always [None]. What the queries show is kept then, which it is otherwise only for those
    with a [limit], a [skip] or a [$text].

    [each] does all of these before it returns, one after another unless given. If the reading takes long, they can go on at the
    same time.

    [failed] is asked when something could not be read that nobody waits for, and says whether to try that again at once. Otherwise
    that is done with the next change. *)

val fan : t -> news Fanout.t
(** Nobody listens to it as long as nothing is observed. *)

val is_observed : t -> bool

type found = int * (int * Bson.t) Seq.t
(** As of when, and the documents in the order of the query, each with its place. They are gone through once, and if nothing is kept of what the query shows
    each is told before the next one is asked for. *)

val observe :
  t -> ?known:(int -> bool) -> ?text:(unit -> Query.Text_index.t option) -> ?settled:(unit -> unit) -> ?alone:(unit -> found) ->
  read:(Backend.query -> unit -> found) -> Backend.query -> (Observer.move -> unit) -> unit -> unit
(** Tells what the query finds before it returns, and from then on what changes, until the function that it returns is called. After all that was found, and
    after all that a commit has changed, it calls [settled].

    [read query ()] reads. It runs outside of all locks, and its first argument alone may prepare it. More than the [fields] that it is asked for does no harm.

    A query that others observe already need not be read, if they know all that this one has to see: what the caller has
    written, above all. [known at] says so, where they read at [at] and have heard of everything since that was told. Without
    it that is when nothing waits in the {!fan}. The collation of the collection has to be {!Observer.said} in the query.

    [alone] reads instead if nothing is kept of what the query shows, so that nobody else needs that: for who does not want to be told of each document, but
    only how many there are for example.

    [text] is the index of the texts, as the collection has it now: by it a [$text] is asked of each document that changes, and if there is another one
    the query is read again. Where nobody knows it that happens with every change.
    @raise Query.Refused.Refused and whatever [read] raises *)

val watch : t -> ?after:int -> (Backend.change -> unit) -> unit -> unit
(** Tells of each change from now on, and not of those up to [after], until the function that it returns is called. *)
