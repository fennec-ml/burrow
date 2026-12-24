(** What a plan leads to, in the order that it says, and what of it a selector lets through. *)

type t

type range = Query.Plan.range = { lo : string; hi : string option }
type place = Query.Plan.place = { frame : Query.Cell.frame; areas : Query.Area.t list }
type value = Query.Plan.value = { turned : bool; within : range list; place : place option }

type run = {
  table : Burrow_lmdb.dbi;
  index : bool;  (** whose entries are the keys of documents; or else it has documents *)
  prefix : int;  (** how many bytes all its keys share *)
  ranges : (range * bool) list;  (** as those of a {!Burrow_core.Query.Plan.type-run} *)
  values : value list;  (** what else is asked of the values in the keys, from the first one on, the id being the last: nothing, if there are no more *)
  inside : value list;  (** and what in the ranges that are inside *)
  turns : bool list;
      (** the first values, with the way that each is turned, if those that have the same ones come the other way around: down from one group to the next and up
          in each, or up and down. Nothing if they come as they lie. It is for all runs of a part or for none, and not with [each] *)
}

(** Where entries have what their documents are to be sorted by. *)
type key = {
  turned : bool list;  (** the values in them, as far as they are needed, and which way they are turned *)
  fields : (int * bool) list;  (** the [places] of a {!Burrow_core.Query.Plan.type-sort_key} *)
  is_whole : bool;
  leads : int;  (** as there *)
  before : int;  (** or 0 if all entries have the same ones: the scan ends with the first one that comes too late *)
}

type part = {
  backwards : bool;
  runs : run list;  (** several are merged, by what follows their prefixes *)
  certain : bool;  (** the selector lets through what they lead to, unless a key does not say for sure whether its place is in the areas *)
  key : key option;  (** for {!Sort.take}, which then does without most of the documents *)
}

(** When a document is looked for among those that were there already, and left out if it is one of them. *)
type once =
  | Never
  | If_several  (** if it has several entries in this index *)
  | Always

type how = {
  once : once;
  each : int;
      (** only one document that passes, for all keys that begin with the same values, so many; 0 for all of them. Not for merged runs, and the [values]
          of the run have to tell of so many which way they are turned *)
  nulls : int;
      (** bit by bit, the values that must not be null for that: behind an entry with a null there, which can stand for nothing as well, comes the
          next one. The [values] have to tell of these, too *)
  whole : int;  (** a key with so many bytes before the id may have lost its end *)
}

val open_ : Burrow_lmdb.txn -> records:Burrow_lmdb.dbi -> how -> at_once:int -> part list -> t
(** The parts, one after the other. No more than [at_once] documents are given in one go. To be closed before the transaction
    ends. Raises [Invalid_argument] if a run has fewer values than [each] and [nulls] speak of, or has [turns] and others of its part have none. *)

val close : t -> unit
val at_end : t -> bool

val documents : t -> int
(** How many it has looked at. *)

val spent : t -> int
(** The same, and one more for each few entries that have taken as long. *)

val passed : t -> int array
(** For each run of all parts, how many of its entries or records were read so far. *)

(** Each of these goes on for a while, but not for long, since other domains may have to wait for this one meanwhile. So less
    can come than was asked for, even nothing, before the end. *)

val next : ?steps:int -> t -> Query.Selector.test option -> most:int -> Raw.t list
(** The test is for all that is not certain. After so many [steps], entries or documents, the call ends. *)

val fill : ?steps:int -> ?most:int -> t -> Query.Selector.test option -> unit
(** As [next], for others in C who use the batch where it is. *)

val items : t -> Raw.t list
(** What they left of it. *)

val count : t -> Query.Selector.test option -> int * Raw.t list
(** How many it is sure about, and the others. Documents that are certain are not looked at. *)

val skip : t -> most:int -> int
(** Passes over so many, whatever they are. *)

(** About how many of all entries in its ranges a scan reads, where a jump is as much as a few of them, and how many of them it gives. *)
type trial = { read : int; fit : int; all : int }

val try_ : t -> steps:int -> trial
(** After so many steps at some places all over the range, for a scan that was just opened with one range of one run. It looks at no document. *)

val admits : value list -> whole:int -> string -> id:string -> bool
(** Whether a run with these values stops at such a key, which ends with the id, or passes it by. *)

type way
(** Room for a way into a range. It leads through the pages of the file, and is good until the transaction ends or writes. *)

val nowhere : unit -> way
(** One that has not begun yet. *)

val estimate : Burrow_lmdb.txn -> Burrow_lmdb.dbi -> range -> way -> int
(** About how many keys there are. It takes a few steps, however many they are, and is exact if they lie close together. The way leads to the first of them
    then. *)

val go_on : t -> way -> unit
(** The scan was just opened, with that range and no other one, and has no [turns]. It need not look for the beginning any more. *)

val ends : string -> turned:bool list -> int list
(** Where the first values of a key end, turned as these say, as far as it has them. *)
