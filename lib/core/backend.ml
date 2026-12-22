(** What a collection can do, whichever kind of database it is in: {!Memory} is one, {!Burrow_db} has all of them. *)

type handle = { stop : unit -> unit }

type query = {
  selector : Bson.t;
  sort : Bson.t;
  skip : int;
  limit : int;  (** 0 for none *)
  fields : Bson.t;  (** the projection *)
}

let query ?(selector = Bson.Document []) ?(sort = Bson.Document []) ?(skip = 0) ?(limit = 0) ?(fields = Bson.Document []) () =
  { selector; sort; skip; limit; fields }

(** Whatever MongoDB refuses raises {!Query.Refused.Refused} with its number. *)
module type S = sig
  type collection

  (** {2 Writing} *)

  val insert : collection -> Bson.t -> string
  (** Returns the [_id] as a string. A document without one gets one. *)

  val update : collection -> multi:bool -> upsert:bool -> ?filters:Bson.t list -> Bson.t -> Bson.t -> int
  (** [update c ~multi ~upsert selector change], and how many matched. The change is [{$set: …}] and its like, a whole document,
      or an [Array] with a pipeline. [filters] are the [arrayFilters]. *)

  val remove : collection -> Bson.t -> int
  (** All that match, and how many they were. *)

  (** {2 Reading} *)

  val find : collection -> query -> Bson.t list
  val find_one : collection -> query -> Bson.t option

  val iter : ?size:int -> collection -> query -> (Bson.t -> unit) -> unit
  (** For more documents than fit into memory: reads [size] at a time (1000), and others write meanwhile. What they write may or
      may not be among it. No document comes twice. *)

  val count : collection -> Bson.t -> int

  val aggregate : collection -> Bson.t list -> Bson.t list
  (** Can read the other collections of the database, and write to them with [$out] and [$merge]. *)

  val distinct : collection -> string -> Bson.t -> Bson.t list

  (** {2 Live queries} *)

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

  val fence : collection -> (unit -> unit) -> unit
  (** Runs this once the observers know of all that this program has written to the collection up to now. *)

  (** {2 Indexes and rules} *)

  val ensure_index :
    ?partial:Bson.t -> ?expire_after:float -> collection -> name:string -> keys:Bson.t -> unique:bool -> sparse:bool -> unit
  (** Nothing happens if there is the same one already. A [partial] index has only the documents that match, and
      [expire_after] removes a document that many seconds after the date in its field; in memory they stay. *)

  val drop_index : collection -> name:string -> unit
  val index_names : collection -> string list

  val ensure_validator : collection -> Bson.t option -> unit
  (** A document that does not match this, usually a [{$jsonSchema: …}], is refused. One that did not match before it was there
      can still be changed. *)
end
