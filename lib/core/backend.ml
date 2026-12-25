(** What a collection can do, whichever kind of database it is in: {!Memory} is one, {!Burrow_db} has all of them. *)

type handle = { stop : unit -> unit }

type query = {
  selector : Bson.t;
  sort : Bson.t;
  skip : int;
  limit : int;  (** 0 for none *)
  fields : Bson.t;  (** the projection *)
  collation : Bson.t option;  (** as [{locale: "en", strength: 2}]; the default one of the collection if there is none *)
}

(** [query ~selector ~sort ~limit:20 ()]: all documents, unless something else is said.
    @raise Query.Refused.Refused if [skip] or [limit] is negative (2) *)
let query ?(selector = Bson.Document []) ?(sort = Bson.Document []) ?(skip = 0) ?(limit = 0) ?(fields = Bson.Document []) ?collation () =
  let not_negative name n = if n < 0 then Query.Refused.refuse 2 "BSON field '%s' value must be >= 0, actual value '%d'" name n in
  not_negative "skip" skip;
  not_negative "limit" limit;
  { selector; sort; skip; limit; fields; collation }

(** One of several writes, see {!S.write}. *)
type write =
  | Insert of Bson.t
  | Update of { selector : Bson.t; change : Bson.t; multi : bool; upsert : bool; filters : Bson.t list }
      (** [change] is [{$set: …}] and its like or an [Array] with a pipeline, but no whole document *)
  | Replace of { selector : Bson.t; document : Bson.t; upsert : bool }  (** the first that matches keeps its [_id] and nothing else *)
  | Remove of { selector : Bson.t; multi : bool }  (** all that match, or the first *)

(** What came of them. *)
type written = {
  inserted : int;
  matched : int;  (** by updates and replacements *)
  modified : int;  (** of these, the ones that are not as they were *)
  removed : int;
  upserted : (int * Bson.t) list;  (** which of the writes, counted from 0, made a document, and its [_id] *)
  refused : (int * exn) list;  (** which were refused, and what each of them would have raised *)
}

(** What happened to a document, see {!S.watch}. *)
type change =
  | Inserted of Bson.t
  | Updated of Bson.t  (** as it is now *)
  | Removed of Bson.t  (** its [_id] *)
  | Unknown
      (** anything can have changed. Only a server says that, when a collection was dropped or renamed there, or was out of reach for
          longer than the server remembers *)

(** Whatever MongoDB refuses raises {!Query.Refused.Refused} with its number.

    A [collation] says how texts are compared: [{locale: "en", strength: 2}] takes ["Ada"] and ["ada"] for the same, and
    [{locale: "sv"}] sorts as they do in Sweden. Without one it is the default of the collection, see {!S.ensure_collation}, or their
    bytes. [{locale: "simple"}] means the bytes, whatever the default is. *)
module type S = sig
  type collection

  (** {2 Writing} *)

  val insert : collection -> Bson.t -> string
  (** Returns the [_id] as a string. A document without one gets one. *)

  val insert_many : collection -> Bson.t list -> string list
  (** In one go, which is much faster than one by one. If one of them is refused, that is raised; those before it are there then, and
      those after it are not. *)

  val update : collection -> ?multi:bool -> ?upsert:bool -> ?filters:Bson.t list -> ?collation:Bson.t -> Bson.t -> Bson.t -> int
  (** Changes the first document that matches, or with [multi] all of them, and says how many matched. With [upsert] there is a new one if none did.
      {[ Burrow_db.update orders (Shell.doc "{ total: { $gte: 100 } }") (Shell.doc "{ $set: { shipping: 0 } }") ~multi:true ]}
      The change is [{$set: …}] and its like, an [Array] with a pipeline, or a whole document, which can only be for one. [filters] are the
      [arrayFilters]. *)

  val remove : ?collation:Bson.t -> collection -> Bson.t -> int
  (** All that match, and how many they were. *)

  val write : ?ordered:bool -> ?collation:Bson.t -> collection -> write list -> written
  (** Any writes in one go, and all there is to know of what came of them.
      {[
        write stock
          Backend.
            [ Insert shoe; Update { selector = sock; change = one_less; multi = false; upsert = false; filters = [] };
              Remove { selector = sold_out; multi = true } ]
      ]}
      The first one that is refused is raised; those before it are done then, and those after it are not. If they are not [ordered]
      the others are done all the same, and [refused] says which were not. *)

  val find_and_update :
    ?sort:Bson.t -> ?fields:Bson.t -> ?filters:Bson.t list -> ?upsert:bool -> ?after:bool -> ?collation:Bson.t -> collection -> Bson.t -> Bson.t ->
    Bson.t option
  (** Changes the first document that matches as {!update} does, and gives it back as it was, or as it is [after] that. Of several
      who ask at the same time each gets another one, which makes a queue of a collection:
      {[ find_and_update jobs (Shell.doc "{ state: 'waiting' }") (Shell.doc "{ $set: { state: 'taken' } }") ~sort:(Shell.doc "{ since: 1 }") ~after:true ]} *)

  val find_and_remove : ?sort:Bson.t -> ?fields:Bson.t -> ?collation:Bson.t -> collection -> Bson.t -> Bson.t option
  (** Removes the first document that matches, and gives it back. *)

  (** {2 Reading} *)

  val find : collection -> query -> Bson.t list
  (** A selector can also be written as text, like every other document:
      {[
        let unpaid = Shell.doc "{ paid: false, total: { $gte: 100 } }" in
        Burrow_db.find orders (Backend.query ~selector:unpaid ~sort:(Shell.doc "{ total: -1 }") ~limit:20 ())
      ]}
      Without a [sort] they come in any order: in memory in that of the inserts, and on disk in that of the [_id]s, which are random texts if nobody gave
      any. So a test in memory does not notice that a [sort] is missing. *)

  val find_one : collection -> query -> Bson.t option

  val iter : ?size:int -> collection -> query -> (Bson.t -> unit) -> unit
  (** For more documents than fit into memory: reads [size] at a time (1000), and others write meanwhile. What they write may or
      may not be among it. No document comes twice. *)

  val count : ?collation:Bson.t -> collection -> Bson.t -> int

  val estimated_count : collection -> int
  (** Of all documents, at once however many there are. A server that was not shut down as it should be can be a little wrong. *)

  val aggregate : ?collation:Bson.t -> collection -> Bson.t list -> Bson.t list
  (** Can read the other collections of the database, and write to them with [$out] and [$merge], which a transaction cannot (263).
      {[
        Burrow_db.aggregate orders (Shell.docs "[ { $match: { paid: true } }, { $group: { _id: '$item', sold: { $sum: '$count' } } } ]")
      ]} *)

  val iter_aggregate : ?size:int -> ?collation:Bson.t -> collection -> Bson.t list -> (Bson.t -> unit) -> unit
  (** For a result that should not be in memory all at once, as {!iter}. *)

  val distinct : ?collation:Bson.t -> collection -> string -> Bson.t -> Bson.t list

  (** {2 Live queries}

      They hear of all writes, whoever writes: this program, another one that has the same database open, and on a server everybody. A function of yours hears
      of one thing after the other, in no transaction and in whichever domain has written, and may read and write. What it raises before the call returns comes
      to you, and what it raises later is dropped.

      For a list that is shown to somebody there is {!Burrow_db.subscribe}. *)

  val observe_changes :
    collection ->
    query ->
    added:(string -> Bson.t -> unit) ->
    changed:(string -> Bson.t -> string list -> unit) ->
    removed:(string -> unit) ->
    handle
  (** Tells what the query finds before it returns, all of it as [added], and from then on what changes. [changed id set cleared]
      has the fields with new values and the names of those that are gone. With a [limit], a document that is pushed out is
      [removed]. *)

  val observe :
    collection ->
    query ->
    added:(Bson.t -> unit) ->
    changed:(Bson.t -> Bson.t -> unit) ->
    removed:(Bson.t -> unit) ->
    handle
  (** The same with whole documents, as the projection leaves them: [changed now before]. *)

  val observe_count : ?collation:Bson.t -> collection -> Bson.t -> (int -> unit) -> handle
  (** Tells how many match, before it returns, and from then on whenever it is another number: once for all that a write or a transaction has changed. *)

  val watch : collection -> (change -> unit) -> handle
  (** Tells of each change from now on, in their order, and of those in a transaction once it is committed. *)

  val fence : collection -> (unit -> unit) -> unit
  (** Runs this once the observers know of all that this program has written to the collection up to now. *)

  (** {2 Indexes and rules} *)

  val ensure_index :
    ?partial:Bson.t -> ?expire_after:float -> ?options:(string * Bson.t) list -> ?collation:Bson.t -> ?name:string -> ?unique:bool ->
    ?sparse:bool -> collection -> keys:Bson.t -> unit
  (** Nothing happens if there is the same one already. Without a [name] it has the one that MongoDB gives it, [email_1]:
      {[ ensure_index users ~keys:(Shell.doc "{ email: 1 }") ~unique:true ]}
      A [partial] index has only the documents that match, and
      [expire_after] removes a document that many seconds after the date in its field; in memory they stay. [options] are for places on
      a plane, a key with ["2d"]: [min] and [max] of both coordinates, unless they are degrees. And for texts, a key with ["text"]:
      [weights], [default_language], and in [language_override] the field in which a document says its own one. And for
      [{"$**": "columnstore"}] the [wildcardProjection], which names the fields that lie side by side in it: whoever counts, groups or adds up by these
      reads nothing else of the documents. A MongoDB server has no such index, so nothing is made there, and the answers are the same.

      With a [collation] a [unique] index refuses what is the same to it, and it finds texts for the queries that have the same one:
      {[ ensure_index users ~keys:(Shell.doc "{ email: 1 }") ~unique:true ~collation:but_for_case ]} *)

  val drop_index : collection -> name:string -> unit
  val index_names : collection -> string list

  val ensure_collation : collection -> Bson.t -> unit
  (** The one that all its queries and indexes have which say none, and its [_id]s too. It belongs to a collection from its beginning:
      this makes one that is not there yet, and refuses (48) one that is there with another or without any. So it comes before
      everything else that is said of the collection. A live query keeps the one that was there when it began. *)

  val ensure_validator : collection -> Bson.t option -> unit
  (** A document that does not match this, usually a [{$jsonSchema: …}], is refused (121), and the message says which parts of it are not met. One that did
      not match before it was there can still be changed. *)
end
