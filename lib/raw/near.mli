(** The documents of an index of places, from near to far. It looks at no more of them than are wanted, and a few that may be as
    near.

    {[
      let near = Near.open_ txn ~records way centre ~at_once:20 in
      Near.next near ~path ~certain:false ~others:(Query.Matcher.test others) ~most:20 ~measure
    ]} *)

type t

type way = {
  table : Burrow_lmdb.dbi;  (** the entries of the index *)
  begins : Scan.range list;  (** the bytes before the place, each as the beginning of a range *)
  values : Scan.value list;  (** what is asked of the values in the keys, from the first one on: nothing, if there are no more *)
  frame : Query.Cell.frame;
  points : bool;  (** there is nothing else than points in it *)
  once : bool;  (** a document can have several entries, and counts the first time *)
  whole : int;  (** a key with so many bytes before the id may have lost its end *)
  behind : (float * string) option;  (** the last document that was given in an earlier search: how {!far} it was, and its key *)
}

val open_ : Burrow_lmdb.txn -> records:Burrow_lmdb.dbi -> way -> Query.Geo.centre -> at_once:int -> t
(** No more than [at_once] documents are given in one go. To be closed before the transaction ends. *)

val close : t -> unit
val at_end : t -> bool

val keys : t -> int
(** How many entries of the index it has looked at. *)

val documents : t -> int

val far : t -> path:Query.Path.t -> distance:(Raw.t -> float) -> Raw.t -> float
(** How far a document is that was found: exactly the number by which it has its place among the others.
    @param distance what it is if C cannot measure it *)

val next : t -> path:Query.Path.t -> certain:bool -> others:Query.Selector.test -> most:int -> measure:(Raw.t -> float option) -> Raw.t list
(** The next ones. It goes on for a while, but not for long, so less can come than was asked for, even nothing, before the end.
    @param path where the places are
    @param certain the keys say all that is asked for beside the place
    @param others that
    @param measure how far a document is that C is not sure about, or [None] if it is not wanted *)
