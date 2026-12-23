(** What a plan leads to, in the order that it says, and what of it a selector lets through. *)

type t

type range = Query.Plan.range = { lo : string; hi : string option }
type run = Query.Plan.run = { prefix : int; ranges : range list }

type part = {
  table : Burrow_lmdb.dbi;
  entries : bool;  (** it is an index, whose values are the keys of the documents *)
  backwards : bool;
  runs : run list;
}

val open_ : Burrow_lmdb.txn -> records:Burrow_lmdb.dbi -> once:bool -> at_once:int -> part list -> t
(** The parts, one after the other; [once] leaves out a document that was there already. No more than [at_once] are given
    in one go. To be closed before the transaction ends. *)

val close : t -> unit
val at_end : t -> bool

(** Each of these goes on for a while, but not for long, since other domains may have to wait for this one meanwhile. So less
    can come than was asked for, even nothing, before the end. *)

val next : t -> Query.Matcher.test option -> most:int -> Raw.t list

val fill : t -> Query.Matcher.test option -> unit
(** As [next], for others in C who use the batch where it is. *)

val items : t -> Raw.t list
(** What they left of it. *)

val count : t -> Query.Matcher.test option -> int * Raw.t list
(** How many it is sure about, and the others. *)

val skip : t -> most:int -> int
(** Passes over so many. *)

val passed : t -> int array
(** What it took so far: how many documents were looked at, and behind that for each part how many of its entries, or records,
    were read. *)
