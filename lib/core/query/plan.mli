(** How a query finds its documents: by [_id], through an index, for the branches of an [$or] through the same one at once or through one for each, or by
    looking at all of them. This serves the collections in memory and those on disk, which keep their indexes ['i] in their own ways, but both
    as entries in the order of {!Key.val-entries}.

    {[
      let plan = Query.Plan.choose collection selector order ~reading:true ~wanted:20 in
      if plan.sorted then Seq.take 20 (matching plan) (* they come in the order that is wanted *) else sorted (matching plan)
    ]} *)

type range = { lo : string; hi : string option }
(** The keys from [lo] up to and without [hi], or to the end. *)

type run = {
  prefix : int;  (** the bytes that all its keys share *)
  ranges : (range * bool) list;
      (** apart, in the order of the scan, and of each whether the places in its keys are inside of what is asked for, so that nobody has to
          look, see {!asked_inside} *)
}

type place = { frame : Cell.frame; areas : Area.t list }
(** In a key the place is a {!Cell}, which has to be in all of these. *)

type value = {
  turned : bool;  (** all bytes of it, as in a key that goes down *)
  within : range list;  (** in their order, and apart; any value if there are none *)
  place : place option;
}

type 'i source =
  | Records  (** the documents themselves, by the encoded [_id] *)
  | Entries of 'i

(** What the documents are still to be sorted by, as far as the entries have it. *)
type sort_key = {
  places : (int * bool) list;  (** of the first fields: the number of the value in an entry, or -1 for the [_id] behind them, and whether it goes the other way *)
  is_whole : bool;  (** that is all of them *)
  leads : int;  (** so many of them rise from one entry to the next while the values before the first of these stay the same *)
  before : int;  (** so many values *)
  steady : bool;  (** which are the same in all entries, so that nothing is left to be found behind the first one that comes too late *)
}

val no_key : sort_key

type 'i scan = {
  source : 'i source;
  runs : run list;  (** several are merged, by what follows their prefixes *)
  points : bool;  (** each range is one key: of an [_id] just this one, not whatever begins like it *)
  values : value list;
      (** what else is asked of the values in a key, from the first one on, and of the [_id] behind them, if that is one more; nothing of those that are not here *)
  backwards : bool;
  turns : int;
      (** if not 0, entries with the same first values, so many, are a group: from one to the next it goes as [backwards] says, and in each of them the
          other way *)
  once : bool;  (** a document can come up more than once, and counts the first time *)
  certain : bool;  (** what it leads to matches, but where a cell is on the border of an area *)
  sort_key : sort_key;
}

val scan : 'i source -> run list -> 'i scan
(** What is in these ranges, forwards, of which nothing else is known. *)

(** An index of places that gives the documents from near to far. *)
type 'i nearest = {
  index : 'i;
  begins : range list;  (** the values before the place, of which its keys begin with one *)
  beside : value list;  (** as the values of a scan *)
  frame : Cell.frame;
  points : bool;  (** there is nothing else than points in it *)
  certain : bool;  (** the keys say all that is asked for beside the place *)
}

type 'i t = {
  scans : 'i scan list;  (** all of them count, and a document may come up in more than one *)
  nearest : 'i nearest option;  (** this and no scans, for a [$near] without another order *)
  text : 'i searched option;  (** or this, for a [$text] *)
  merged : bool;  (** their runs are merged as if they were of one scan; otherwise one comes after the other *)
  sorted : bool;  (** they give the documents in the order that was asked for *)
  loose : bool;  (** those that are equal in it come by other fields of the index, even if they were to come [as_inserted] *)
  each : int;  (** only one document for all entries that begin with the same values, so many of them; 0 for every document *)
  nulls : int;  (** bit by bit, the values of an entry that must not be null for that: otherwise the next one counts as well *)
  exact : bool;  (** and only documents that match *)
  whole : bool;  (** all there is is looked at, to find some of it *)
  instead : (int * 'i t Lazy.t) option;  (** what to do if the first documents, so many, were not enough *)
}

and 'i searched = {
  words : 'i Text_way.t;
  others : (Matcher.t * 'i t) option;  (** if it stands in an [$or], what the other branches are about, and how to find it *)
}

val of_scan : 'i scan -> 'i t
(** This one alone, in its order. *)

type about = {
  spec : Key.spec;
  arrays : int list;  (** of each field, {!Path.arrays} of all documents together *)
  cut : bool;  (** some keys are not whole, so that the entries are not quite in order *)
}

(** What there is to do for one document, where the step from one entry of an index to the next costs 1. *)
type costs = {
  lying : int;  (** to look at it where it lies among all of them *)
  tested : int;  (** to read an entry and look at its later values, which are asked for something *)
  fetched : int;  (** to go to it from an entry *)
  asked : int;  (** to ask it for one more thing than the first *)
  placed : int;  (** to bring it into the order of insertion, where that is wanted *)
  compared : int;  (** into any other, if it is not among the first ones that are wanted *)
  sorted : int;  (** and what more it is if it may be one of them *)
}

(** How many entries a scan reads, and how many of them are what it asks for. *)
type reads = { read : int; fit : int }

type 'i by_entries
(** How entries are sorted. *)

(** What there is to choose from. *)
type 'i collection = {
  collation : Collation.t option;  (** the one of the [_id]s, by which {!Records} are ordered *)
  indexes : 'i list;
  insisted : bool;  (** one of them has to be used, whether it helps or not, and even if it leaves some documents out *)
  about : 'i -> about;
  on_path : 'i -> Key.view -> 'i option;
      (** of an index on [$**], what {!Key.on_path} makes of it. Only these are used, as many as there are paths of which something is asked *)
  by_id : bool;  (** {!Records} are in the order of their [_id], and are found by it *)
  long_ids : bool;  (** as [cut], for the records *)
  ties_by_id : bool;  (** and so are those that have the same key in an index; otherwise they come as they were inserted *)
  as_inserted : bool;  (** a query without a sort wants that order; otherwise it takes any *)
  by_entries : 'i by_entries option;
      (** if whoever sorts can take entries for it, and fetches no more documents than it takes to know the first ones. Then a scan can turn in each group,
          too *)
  documents : int;
  estimate : 'i scan -> int;  (** about how many entries its ranges have; this is asked where several ways would do *)
  tried : 'i scan -> entries:int -> steps:int -> reads;
      (** what comes of so many, with what is asked of later values, as far as some steps can tell; it is asked where much depends on it *)
  costs : costs;
}

val by_entries : alike:('i scan -> int * int) -> 'i by_entries
(** @param alike of the first entry on a way with a [sort_key]: how many there are about with the same values before those that lead, and how many of these have also the
      same one of the first of those *)

val choose : 'i collection -> Matcher.t -> Sorter.t -> reading:bool -> wanted:int -> 'i t
(** [reading] unless the documents only have to be counted; [wanted] is how many are read at most, [max_int] for all. A [$near]
    is one more condition here.
    @raise Refused.Refused for a [$text], as {!Text_way.choose}, with 291 if another branch of its [$or] has no index, and as a mongod if one on
      [$**] is [insisted] on that cannot tell what is asked *)

val choose_near : 'i collection -> Matcher.t -> Sorter.t -> reading:bool -> wanted:int -> 'i t
(** The same for a collection that can go through an index from near to far, see {!type-nearest}.
    @raise Refused.Refused with 291 for a [$near] that no index is for, as MongoDB does *)

val nothing_near : unit -> 'a
(** @raise Refused.Refused (291) for there is no index to look for what is near *)

val towards : 'i collection -> Matcher.t -> 'i -> 'i t option
(** By this index from near to far, if it can do that: for who has begun with it and wants more. *)

val one_of_each : 'i collection -> ?collation:Collation.t -> ?most:int -> Matcher.t -> Grouping.single -> other:'i t -> 'i t option
(** One document of each group of those that match, if there is an index in which one can jump from one group to the next; it may give some more.
    [instead] is the [other] plan, which leads to all of them, and how many jumps cost as much as that.

    If the groups are the elements of arrays, a null has to be looked for by itself, since an entry does not tell it from nothing.
    @param most what it costs without any plan, if somebody can have the groups in another way that takes less *)

val whole_group : string -> 'i t -> 'i t
(** Of such a plan, what leads to all documents of one group: to the entries that begin with this. *)

val to_read : ?wanted:int -> 'i collection -> 'i t -> int
(** What it costs to read all documents that a plan leads to, and to sort them if need be.
    @param wanted no more than the first ones of these, so many, are kept by a sort, and read if it sorts entries *)

val to_sort : costs -> wanted:int -> int -> int
(** What it costs to have the first of so many. *)

val map : ('i -> 'j) -> 'i t -> 'j t
(** The same with something else for each index. *)

val within : ('i scan -> range list) -> 'i t -> 'i t
(** What of its scans lies in some ranges as well, which can be others for each, and are in the order of the scan. *)

val asked_inside : run -> value list -> value list
(** What of all that is asked of the values is still to be asked in those of its ranges that are inside: not where the place is. Nothing if it
    has none of them. *)

val run : ?prefix:int -> range list -> run
(** Of which none is inside of anything. *)

val all_ranges : run -> range list

val everything : range
val is_everything : 'i scan -> bool

val sorts_entries : 'i t -> bool
(** Whether its entries have all that is sorted by. *)

val range : Bounds.range -> range

val point : string -> range
(** All that begins with this: of encoded values, that is one. *)

val explain : 'i collection -> 'i t -> Bson.t
(** The stages as [explain] names them. *)
