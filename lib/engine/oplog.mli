(** What was written, in order, in the same transaction that wrote it: for change streams, for replicas, and for taking a
    backup forward to a later moment.

    A new document is in it as it is, and a change as {!Query.Delta} has it. So an entry can only be applied to what was there
    before it, which the numbers tell. *)

type op = Insert | Update | Delete | Command  (** of the catalog; its document says what *)

type what =
  | Nothing
  | Document of string  (** encoded; for an update what has taken the place of another *)
  | Changed of Query.Delta.t

type entry = {
  lsn : int64;  (** counts from 1 *)
  time : Clock.time;
  wall : float;
  op : op;
  ns : string;  (** the collection *)
  id : Bson.t;
  what : what;
}

val encode : entry -> string
val decode : string -> entry

type place = { lsn : int64; time : Clock.time }
(** Behind an entry. *)

val start : place
(** Before all of them. *)

(** {2 For the engine} *)

type t

val open_ : keep:int -> Store.t -> t
(** With [keep] zero nothing is logged. *)

val kept : t -> bool

val resume : t -> _ Store.txn -> unit
(** To be called first in every write transaction: another process may have written. *)

val append : t -> [ `W ] Store.txn -> op -> ns:string -> id:Bson.t -> what -> unit

val record : t -> [ `W ] Store.txn -> entry -> unit
(** As it was given elsewhere, with its number. *)

val trim : t -> [ `W ] Store.txn -> unit
(** To the last [keep]. *)

val read : t -> _ Store.txn -> after:place -> ?ns:string -> ?bytes:int -> int -> entry list * place
(** Looks at so many of the next, or until those that it gives have so many bytes, and says how far it got.
    @param ns gives only those of this collection, and all that are of the catalog *)

val goes_on : t -> _ Store.txn -> after:place -> bool
(** Whether all that came after it is still there. *)

val first : t -> _ Store.txn -> int64
(** 0 if there are none. *)

val last : t -> _ Store.txn -> place

val at : t -> _ Store.txn -> Clock.time -> place option
(** Behind all that are not later than this time; [None] if some of those after it may have been trimmed. *)
