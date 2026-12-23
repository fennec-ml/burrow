(** How a query finds its documents: by [_id], through an index, through one for each branch of an [$or], or by looking at all
    of them. This serves the collections in memory and those on disk, which keep their indexes ['i] in their own ways, but both
    as entries in the order of {!Key.entries}.

    {[
      let plan = Query.Plan.choose collection selector order ~wanted:20 in
      if plan.sorted then (* the first 20 that match are the answer *)
    ]} *)

type range = { lo : string; hi : string option }
(** The keys from [lo] up to and without [hi]. *)

type run = { prefix : int;  (** the bytes that all its keys share *) ranges : range list }
(** Ranges one after the other. *)

type 'i source =
  | Records  (** the documents themselves *)
  | Entries of 'i

type 'i scan = {
  source : 'i source;
  runs : run list;  (** several are merged, by what follows their prefixes *)
  backwards : bool;
}

type 'i t = {
  scans : 'i scan list;  (** all of them count, and a document may come up in more than one *)
  sorted : bool;  (** they give the documents in the order that was asked for *)
  loose : bool;  (** those that are equal in it come by other fields of the index, even [by_insertion] *)
  exact : bool;  (** and only documents that match, each once *)
  whole : bool;  (** every document of the collection is looked at, to find some of them *)
}

type facts = {
  spec : Key.spec;
  multikey : bool;  (** some document has an array here, and so several entries *)
  cut : bool;  (** some keys are not whole, so that the entries are not quite in order *)
}

(** What there is to choose from. *)
type 'i collection = {
  indexes : 'i list;
  facts : 'i -> facts;
  long_ids : bool;  (** as [cut], for the records *)
  by_id : bool;  (** the documents lie by their encoded [_id]; otherwise that has an index like any other *)
  by_insertion : bool;
      (** Entries with the same key lie in the order in which the documents came, and a query without a sort wants that order too.
          Otherwise they lie in the order of the ids, and such a query takes any. *)
  count : 'i scan -> most:int -> int;
      (** how many entries a scan has, or [most] if there are more; this is asked where several ways would do *)
}

val choose : 'i collection -> Matcher.t -> Sorter.t -> wanted:int -> 'i t
(** [wanted] is how many documents are read at most, [max_int] for all. *)

val is_everything : 'i scan -> bool

val explain : 'i collection -> 'i t -> Bson.t
(** The stages as [explain] names them. *)

(** {2 Ranges} *)

val everything : range

val point : string -> range
(** All that begins with this: of encoded values, that is one. *)

val is_point : range -> bool

val union : range list -> range list
(** In order and apart. *)
