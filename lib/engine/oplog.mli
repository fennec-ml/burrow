(** What was written, in order, in the same transaction that wrote it: for change streams, for replicas, and for taking a
    backup forward to a later moment.

    An entry has the whole document as it became, or the id of one that is gone. Applying it twice does no harm. *)

type op = Insert | Update | Delete | Command  (** of the catalog; its [doc] says what *)

type entry = { lsn : int64;  (** counts up, with gaps *) ts : float; op : op; ns : string;  (** the collection *) id : Bson.t; doc : Bson.t option }

val entry_of_bson : Bson.t -> entry
val bson_of_entry : entry -> Bson.t

(** {2 For the engine} *)

type t

val open_ : keep:int -> Store.t -> t
(** With [keep] zero nothing is logged. *)

val resume : t -> _ Store.txn -> unit
(** To be called first in every write transaction: another process may have written. *)

val append : t -> [ `W ] Store.txn -> op -> ns:string -> id:Bson.t -> string option -> unit
(** The document encoded. *)

val record : t -> [ `W ] Store.txn -> entry -> unit
(** As it was given elsewhere, with its number. *)

val trim : t -> [ `W ] Store.txn -> unit
(** To the last [keep]. *)

val after : t -> _ Store.txn -> int64 -> limit:int -> entry list
val first : t -> _ Store.txn -> int64
val last : t -> _ Store.txn -> int64
(** 0 if there are none. *)
