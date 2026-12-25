(** Sessions of clients: what belongs together although it comes over several connections.

    A driver makes up a session by itself and sends its id with every command. Here one is known only while there is something
    to know about it: the number of its last write or transaction, or an open cursor. *)

type last =
  | Unknown  (** nothing with a number has come yet, since this process began *)
  | Written  (** the number is that of a write which can come again *)
  | Open of Transaction.t * Bson.t  (** with what its first statement {!Stable.asked} *)
  | Committed of string list  (** and what it is {!Transaction.safe_by} *)
  | Aborted

type t = private {
  key : string;
  lock : Eio.Mutex.t;  (** its statements with a number come one after the other *)
  mutable number : int64;
  mutable last : last;
  mutable used : float;
}

(** {1 Names} *)

val owner : string option -> string
(** A user can use only their own sessions, for the name of the user is a part of each. *)

val key : owner:string -> Bson.t -> string
(** By the [id] of an [lsid].
    @raise Query.Refused.Refused for anything but a UUID *)

val id : string -> Bson.t
val owner_of : string -> string

val bson : string -> Bson.t
(** With both, as MongoDB lists it. *)

val shown : string -> string
(** For messages, as MongoDB writes it. *)

(** {1 All that are known} *)

type all

val none : unit -> all
val table : all -> (string, t) Hashtbl.t
(** By their keys, to be read. *)

val find : all -> string -> t option

val get : all -> string -> t
(** @raise Query.Refused.Refused (261) if there are too many *)

val use : all -> string -> unit
(** It is in use, if it is known. *)

val end_ : all -> string -> unit
(** Its transaction is aborted. *)

val end_all : all -> unit

val lifetime : float
(** The seconds that a session lasts without being used, as drivers know it from [hello]. *)

val expire : all -> transactions_after:int -> unit
(** Ends sessions that were not used for half an hour, and aborts transactions that are older than so many seconds. *)

(** {1 What a number says}

    Each write or transaction of a session has a higher number than the one before. All of these raise {!Query.Refused.Refused}
    for a number that has been passed (225), and one that does not fit. *)

val begin_transaction : t -> int64 -> Bson.t -> (unit -> Transaction.t) -> Transaction.t
(** With this statement. One that was open before is aborted. *)

val open_transaction : t -> int64 -> Bson.t -> Transaction.t
(** To go on with it by this command. *)

val begin_write : t -> int64 -> bool
(** Whether it may have been done before, wholly or in part. *)

val passed : string -> last:int64 -> int64 -> 'a
(** A write whose number is older than the last one of its session. *)

val ended : t -> int64 -> last -> unit
(** The transaction with this number is [Committed] or [Aborted]. *)
