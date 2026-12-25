(** A MongoDB collection in memory. The browser's copy of what a server publishes, and the database of a test.

    {[
      let people = Minimongo.create () in
      let _id = Minimongo.insert people (Bson.doc [ ("name", Bson.str "ada"); ("score", Bson.int 1) ]) in
      let ada = Bson.doc [ ("name", Bson.str "ada") ] in
      ignore (Minimongo.update people ada (Bson.doc [ ("$inc", Bson.doc [ ("score", Bson.int 1) ]) ]));
      Minimongo.fetch (Minimongo.find people ~selector:ada ())
    ]}

    Queries, updates and pipelines are those of {!Query}, and what MongoDB refuses raises {!Query.Refused.Refused}.

    Any domain may use a collection. A read takes the current state, which never changes under it, and no lock. Writes come one
    after another, and observers hear of them in that order, outside the lock: an observer may write, and a slow one holds up
    nobody's write. With several writers at once, a write may return before its observers have heard; see {!on_drained}. *)

type t
type doc = Bson.t

val create : ?gen_id:(unit -> string) -> unit -> t
(** [gen_id] makes the [_id] of a document that has none, {!Query.Id.random_id} otherwise. Other writes wait for it. *)

val plain : ?gen_id:(unit -> string) -> unit -> t
(** The same for a page that takes no query as BSON, from which js_of_ocaml then leaves out what none of its functions asks for, see {!Query.Vocabulary}. *)

(** {2 Writing} *)

val insert : t -> doc -> string
(** Returns the [_id] as a string.
    @raise Query.Refused.Refused if it, or a key of a unique index, is taken *)

val put : t -> doc -> unit
(** Inserts it, or replaces the one with its [_id]: for a copy of what a server says. *)

val update : t -> ?multi:bool -> ?upsert:bool -> ?filters:doc list -> ?collation:doc -> doc -> doc -> int
(** [update t selector change] changes the first one that matches, or with [multi] all, and says how many matched. With [upsert]
    it inserts one if there is none. [filters] are the [arrayFilters]. All of it happens, or nothing. *)

val remove : ?collation:doc -> t -> doc -> int
(** All that match, and how many they were. *)

val remove_id : t -> string -> bool

val modify : t -> ?upsert:bool -> ?filters:doc list -> Backend.query -> doc -> (doc option * doc) list
(** As {!update}, for all that a query finds with its [sort], [skip] and [limit]. Gives back each document as it was before,
    [None] for the one of an [upsert], and as it is now: the very same, by [==], where nothing changed. *)

val take : t -> Backend.query -> doc list
(** Removes all that a query finds, and gives it back. *)

(** {2 Reading} *)

type cursor
(** A query that has not run yet. Each function below runs it. *)

val find : t -> ?selector:doc -> ?sort:doc -> ?skip:int -> ?limit:int -> ?fields:doc -> ?collation:doc -> unit -> cursor
(** Without a [sort] they come in the order in which they were inserted. For the [collation] here and elsewhere see {!Backend.S}. *)

val of_query : t -> Backend.query -> cursor
val query : cursor -> Observer.query
val fetch : cursor -> doc list
val first : cursor -> doc option
val for_each : cursor -> (doc -> unit) -> unit
val map : cursor -> (doc -> 'a) -> 'a list

val rows : cursor -> (int * doc) list
(** The documents as they are, without the projection, each with its place in the order in which all were inserted. It keeps that
    place for good, and among documents that a [sort] finds equal the lower place comes first. *)

val count : cursor -> int
(** How many match the selector, whatever [skip] and [limit] say. *)

val is_empty : cursor -> bool
(** Whether none does. *)

val explain : cursor -> doc
(** How it is run: the [stage] is [IDHACK] for a look at the [_id], [IXSCAN] with the [indexName], [OR] with several
    [inputStages], or [COLLSCAN] for one at every document. *)

val find_one : t -> ?selector:doc -> ?sort:doc -> ?skip:int -> ?fields:doc -> ?collation:doc -> unit -> doc option

val aggregate : ?others:(string -> t) -> ?collation:doc -> t -> doc list -> doc list
(** Runs a pipeline, see {!Query.Aggregate}. [others] has the collections that [$lookup] and its like read, and that [$out] and
    [$merge] write to, all or nothing. Without it there are none. *)

val distinct : t -> key:string -> ?selector:doc -> ?collation:doc -> unit -> doc list

(** {2 Live queries} *)

type handle = { stop : unit -> unit }

val observe_changes :
  cursor ->
  ?added:(string -> doc -> unit) ->
  ?changed:(string -> doc -> string list -> unit) ->
  ?removed:(string -> unit) ->
  unit ->
  handle
(** Tells what the query finds before it returns, all of it as [added], and from then on what changes: [changed id set cleared]
    has the fields with new values and the names of those that are gone. With a [limit] or [skip] the window is kept as it
    should be, and only a write that can move it costs a new look at the collection. *)

val observe :
  cursor -> ?added:(doc -> unit) -> ?changed:(doc -> doc -> unit) -> ?removed:(doc -> unit) -> unit -> handle
(** The same with whole documents, [changed now before]. *)

val follow : cursor -> ?settled:(unit -> unit) -> ?alone:(unit -> Live.found) -> (Observer.move -> unit) -> handle
(** What these are made of. [settled] is called after all that was there, and after all that a write or a transaction has changed. For [alone] see
    {!Live.observe}. *)

val observe_count : t -> ?collation:Bson.t -> Bson.t -> (int -> unit) -> handle
(** Tells how many match, and from then on whenever it is another number. *)

type change_op = Insert | Update | Remove
type change = { op : change_op; id : string; place : int  (** see {!rows} *); new_doc : doc option; old_doc : doc option }

val watch : t -> (change -> unit) -> handle
(** Every single write. *)

val on_drained : t -> (unit -> unit) -> unit
(** Runs this when the observers know of all that is written up to now. *)

(** {2 Indexes and rules} *)

val ensure_index :
  ?partial:doc -> ?expire_after:float -> ?options:(string * Bson.t) list -> ?collation:doc -> ?name:string -> ?unique:bool -> ?sparse:bool -> t -> keys:doc ->
  unit
(** Over fields, dotted paths and arrays included. It serves what one of a MongoDB server does: equality, ranges, [$in] and the
    branches of an [$or], on its first fields, and a sort by them; {!explain} tells. A [unique] one refuses a second document with
    the same key. [partial] is a selector: other documents are not in the index. [expire_after] is only remembered; nothing expires
    here.
    @raise Query.Refused.Refused if [unique] and there are such documents already, or for another index of that name *)

val drop_index : t -> name:string -> unit
val index_names : t -> string list
val indexes : t -> Query.Key.spec list

val ensure_collation : t -> doc -> unit
(** The one that everything here has which says none, and the [_id]s too. A query that is observed already keeps what it had.
    @raise Query.Refused.Refused (48) if there was something here already, with another one or none *)

val set_validator : t -> doc option -> unit
(** Refuses what does not match this, usually a [{$jsonSchema: …}]. A document that did not match before can still be changed. *)

(** {2 Going back} *)

type snapshot

val tx_snapshot : t -> snapshot
(** Costs nothing, however much there is. *)

val tx_restore : t -> snapshot -> unit
(** Makes everything as it was. Observers hear of that as of any other change. *)

(** {2 Several changes as one}

    {[
      let d = Minimongo.draft tasks in
      ignore (Minimongo.insert (Minimongo.view d) task);
      ignore (Minimongo.remove (Minimongo.view d) done_ones);
      if not (Minimongo.publish [ d ]) then try_again ()
    ]} *)

type draft

val draft : t -> draft
(** Costs nothing, however much there is. *)

val view : draft -> t
(** The collection as it was when the draft was made, with what is written here, which nobody else sees yet. *)

val publish : draft list -> bool
(** Does all of it at once. Nothing happens, and it is [false], if somebody else has changed one of the same documents since, taken
    a key that has to be unique, or changed the indexes, the validator or the collation. *)

val overwrite : draft -> unit
(** Does it document by document, whatever others have done to them. *)
