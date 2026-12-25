(** Values of your type in a collection, and queries that the compiler reads. With [Order] from {!Collection}:

    {[
      module Db = Typed.Make (Burrow_db)

      let orders = Db.open_ (Burrow_db.collection db) Order.collection
      let id = Db.insert orders { id = ""; item = "shovel"; total = 40.; paid = false }
      let open_ones = Db.find orders ~where:Order.([%q (not paid) && total >= 10.]) ~sort:Order.([%sort total desc]) ~limit:20 ()
      let () = ignore (Db.update orders ~where:Order.([%q id = "a1"]) Order.([%set paid = true]))
    ]}

    [Typed.Make (Memory)] is the same in a browser.

    What is written meets every check of the type, or {!Sift.Invalid} says all that is wrong with it. A value that a unique index has already is said the same way, at its
    field, with the code ["taken"].

    What is read and does not fit the type, as a document from before a field was added, is left out, and {!notice} hears of the first one of its kind. A field with a
    [[@default …]], an option or a list may be missing. *)

val notice : (string -> unit) ref
(** Writes to [stderr] unless you give it something else to do. *)

(** What is asked of a database. {!Burrow_db}, {!Burrow_core.Memory} and every other {!Burrow_core.Backend.S} has it. *)
module type Store = sig
  type collection

  val insert : collection -> Bson.t -> string
  val insert_many : collection -> Bson.t list -> string list
  val update : collection -> ?multi:bool -> ?upsert:bool -> ?filters:Bson.t list -> ?collation:Bson.t -> Bson.t -> Bson.t -> int
  val remove : ?collation:Bson.t -> collection -> Bson.t -> int
  val find : collection -> Backend.query -> Bson.t list
  val find_one : collection -> Backend.query -> Bson.t option
  val count : ?collation:Bson.t -> collection -> Bson.t -> int
  val distinct : ?collation:Bson.t -> collection -> string -> Bson.t -> Bson.t list
  val aggregate : ?collation:Bson.t -> collection -> Bson.t list -> Bson.t list

  val ensure_index :
    ?partial:Bson.t -> ?expire_after:float -> ?options:(string * Bson.t) list -> ?collation:Bson.t -> ?name:string -> ?unique:bool ->
    ?sparse:bool -> collection -> keys:Bson.t -> unit

  val drop_index : collection -> name:string -> unit
  val index_names : collection -> string list
  val ensure_validator : collection -> Bson.t option -> unit
end

module Make (D : Store) : sig
  type 'a t

  val open_ : (string -> D.collection) -> 'a Collection.t -> 'a t
  (** With its indexes and its validator, see {!prepare}. *)

  val over : D.collection -> 'a Collection.t -> 'a t
  (** The same without looking at the database: for one that has been prepared before. *)

  val prepare : ?failed:(string -> exn -> unit) -> 'a t -> unit
  (** Makes the indexes that are declared and not there, removes those that are no longer declared, and sets the validator. If one of these is refused, as a unique
      index where there are two of a kind, that is raised, or [failed] hears the name of it, and the others go on. *)

  val collection : _ t -> D.collection
  (** For everything that has no type here. *)

  (** {1 Writing} *)

  val insert : 'a t -> 'a -> string
  (** Returns the id. An empty one means that a new one is made. *)

  val insert_many : 'a t -> 'a list -> string list

  val create : 'a t -> 'a -> 'a
  (** {!insert}, and the value as it is stored: with its id. *)

  val save : 'a t -> 'a -> 'a
  (** The document with the id of this value becomes this value, or is made. Without an id it is {!create}. Fields that the type does not know stay as
      they are. *)

  val update : 'a t -> ?multi:bool -> ?upsert:bool -> where:Filter.t list -> Update.t -> int
  (** All that match, or only the first one if not [multi]. Returns how many matched. *)

  val remove : 'a t -> where:Filter.t list -> int

  val telling_taken : _ t -> (unit -> 'b) -> 'b
  (** For what you write by yourself through {!collection}: a value that a unique index has already is said here, too, as {!Sift.Invalid}. *)

  (** {1 Reading}

      Several conditions in [where] have to be met all of them. *)

  val find : 'a t -> ?where:Filter.t list -> ?sort:Sort.t -> ?skip:int -> ?limit:int -> unit -> 'a list
  val find_one : 'a t -> ?where:Filter.t list -> ?sort:Sort.t -> unit -> 'a option

  val project : 'a t -> 'o Projection.t -> ?where:Filter.t list -> ?sort:Sort.t -> ?skip:int -> ?limit:int -> unit -> 'o list
  (** Only some of the fields, as objects that have nothing else:
      {[ List.iter (fun o -> print_endline o#item) (Db.project orders Order.([%fields item; total]) ()) ]} *)

  val count : 'a t -> ?where:Filter.t list -> unit -> int

  val distinct : 'a t -> 'b Sift.field -> ?where:Filter.t list -> unit -> 'b list
  (** Of a list, what lies in it: [Db.distinct orders (Sift.each Order.Fields.tags) ()]. *)

  val aggregate : 'a t -> 'row Sift.t -> ?where:Filter.t list -> Bson.t list -> 'row list
  (** The rows that a pipeline makes. A row that its type does not take is a mistake in one of the two: [Failure]. *)

  (** {1 Live}

      Every live query of the database takes the one and gives the other:
      {[
        let unpaid = Db.query ~where:Order.([%q not paid]) ~limit:3 () in
        Burrow_db.subscribe (Db.collection orders) unpaid (fun found -> show (Db.read orders found))
      ]} *)

  val query : ?where:Filter.t list -> ?sort:Sort.t -> ?skip:int -> ?limit:int -> unit -> Backend.query
  val read : 'a t -> Bson.t list -> 'a list
end
