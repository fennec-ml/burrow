(** How a query finds its documents: by [_id], through an index, through one for each branch of an [$or], or by looking at
    all of them. *)

type source =
  | Records  (** the documents themselves, by [_id] *)
  | Entries of Catalog.index

type run = Scan.run = { prefix : int;  (** the bytes that all its keys share *) ranges : Store.range list }

type scan = {
  source : source;
  runs : run list;  (** several are merged, by what follows their prefixes *)
  backwards : bool;
}

type t = {
  scans : scan list;  (** all of them count, and a document may come up in more than one *)
  sorted : bool;  (** they give the documents in the order that was asked for *)
  exact : bool;  (** and only documents that match, each once *)
  whole : bool;  (** every document of the collection is looked at, to find some of them *)
}

val one_id : scan -> string option
(** The key, if this looks for one document in the records. *)

val single : Store.range -> Store.range
(** Of the records: a point leaves room for one key only, for that is all of an id. *)

val choose :
  Catalog.collection -> Query.Matcher.t -> Query.Sorter.t -> by_id:bool -> limited:bool -> count:(scan -> most:int -> int) -> t
(** [by_id] is {!Place.by_id}. [count] is asked where several indexes would do, and says how many entries a scan has. *)

val explain : t -> Bson.t
(** The stages as [explain] names them. *)
