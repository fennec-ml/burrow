(** How a query finds its documents: by [_id], through an index, through one for each branch of an [$or], or by looking at
    all of them. *)

type source =
  | Records  (** the documents themselves, by [_id] *)
  | Entries of Catalog.index

type run = { prefix : int;  (** the bytes that all its keys share *) ranges : Store.range list }

type scan = {
  source : source;
  runs : run list;  (** several are merged, by what follows their prefixes *)
  values : Scan.value list;  (** what else is asked of the values in the keys *)
  backwards : bool;
  once : bool;  (** a document can come up more than once, and counts the first time *)
}

type t = {
  scans : scan list;  (** all of them count *)
  merged : bool;  (** as if they were one, or else one after the other *)
  sorted : bool;  (** they give the documents in the order that was asked for *)
  exact : bool;  (** and only documents that match *)
  whole : bool;  (** all there is is looked at, to find some of it *)
  instead : (int * t) option;  (** what to do if the first documents, so many, were not enough *)
}

val one_id : scan -> string option
(** The key, if this looks for one document in the records. *)

val single : Store.range -> Store.range
(** Of the records: a point leaves room for one key only, for that is all of an id. *)

type sizes = { documents : int;  (** in the collection *) estimate : scan -> int  (** how many entries a scan has, about *) }

val choose : Catalog.collection -> Query.Matcher.t -> Query.Sorter.t -> reading:bool -> limit:int option -> sizes -> t
(** [reading] unless the documents only have to be counted; [limit] is how many are wanted, the skipped ones included. *)

val explain : t -> Bson.t
(** The stages as [explain] names them. *)
