(** What was written, in order, in the same transaction that wrote it: for change streams, for replicas, and for taking a
    backup forward to a later moment. It is kept only if someone has asked for it, with {!Engine.keep_log}, and {!Engine.oplog_read}
    reads it.

    {[
      let gone (entry : Oplog.entry) = match entry.what with Deleted -> Some (entry.ns, entry.id) | _ -> None in
      match Engine.oplog_read db ~after:seen 1000 with
      | Some (entries, up_to) -> (List.filter_map gone entries, up_to.lsn) (* from there it goes on *)
      | None -> failwith "what came behind this one is not kept any more"
    ]}

    A new document is in it as it is, and a change as {!Query.Delta} has it. So an entry can only be applied to what was there
    before it, which the numbers tell.

    All that one transaction has written has one time, and the transaction gets it when it is committed: so what a reader does not
    see yet is always later than what it sees. *)

type what =
  | Inserted of string  (** the document, encoded *)
  | Replaced of string  (** what has taken its place *)
  | Changed of Query.Delta.t
  | Measured of string  (** in a time series, what has come into one of its buckets, as [Bucket.rows] has it *)
  | Deleted
  | Command of Bson.t  (** a change of the catalog: what was done, with its options or names *)

type share = { ahead : int; all : int }
(** What a transaction has written in one of its databases: so many entries come before that, in databases with smaller names, and so many
    there are in all. *)

type entry = {
  lsn : int;  (** counts from 1 *)
  index : int;  (** which of its transaction it is, from 0 *)
  share : share option;  (** if a client has written in several databases with it *)
  time : Clock.time;  (** of its transaction *)
  session : Bson.t option;  (** what change streams tell of the transaction, if a client has begun it: [txnNumber] and [lsid] *)
  ns : string;  (** the collection, or nothing if it is about all of them *)
  uuid : string;  (** its UUID, 16 bytes; none of a view or a time series *)
  id : Bson.t;  (** of the document *)
  before : string option;  (** the document as it was, if its collection keeps that *)
  what : what;
}

val nth : entry -> int
(** Which it is, from 0, in all databases of its transaction together. *)

val encode : entry -> string
(** By itself, for another machine. *)

val decode : string -> entry

type place = { lsn : int; time : Clock.time }
(** Behind an entry. *)

val start : place
(** Before all of them. *)

type reach = { bytes : int; seconds : float; at_least : float }
(** How far back it goes: for so many seconds, but it takes no more than about so many bytes of the file, unless it would go back less
    than [at_least] seconds then. The last transaction is always there. *)

val usual : reach
(** Three days, and a gigabyte, at least nothing. *)

val resized : ?megabytes:float -> ?hours:float -> reach -> reach
(** As MongoDB says it: it may always become so large, whatever its age, and so many hours are always there, whatever their size. *)

(**/**)

(** {2 Reading} *)

type t

val first : t -> _ Store.txn -> int
(** The number of the first entry that is there. If there are none, it is that of the next one. *)

val last : t -> _ Store.txn -> place
(** Behind all of them. *)

val size : t -> _ Store.txn -> int * int
(** How many there are, and the bytes that they take of the file. *)

val at : t -> _ Store.txn -> Clock.time -> place option
(** Behind all that are not later than this time; [None] if some of those after it may have been dropped. *)

val transaction : t -> _ Store.txn -> Clock.time -> int option
(** The number of the first entry that has exactly this time. *)

val read : t -> _ Store.txn -> after:int -> ?upto:int -> ?ns:string -> ?bytes:int -> int -> (entry list * place) option
(** Looks at so many of the next, or until those that it gives have so many bytes, and says how far it got. [None] if some of
    them have been dropped.
    @param ns gives only those of this collection, and all commands *)

val collections : t -> _ Store.txn -> after:int -> string list option
(** Those that the entries behind this one are about, if they are not too many to look at. *)

(** {2 For the engine} *)

val open_ : ?new_with:reach -> Store.t -> _ Store.txn -> t option
(** [None] if there is nothing yet, and then it is to be {!make}. *)

val make : ?new_with:reach -> Store.t -> [ `W ] Store.txn -> unit
(** Behind that of the catalog.
    @param new_with a database in which nothing was ever written keeps a log from now on, as with {!keep} *)

val reach : t -> reach option
(** [None] if no log is kept. That is written in the database, for all processes that write to it. *)

val kept : t -> bool

val follows : t -> bool
(** What comes was written elsewhere a while ago, and has the time that it had there. *)

val reload : t -> _ Store.txn -> unit
(** Another process may have changed that. *)

type added
(** What one transaction adds. *)

val nothing : added

val added : t -> _ Store.txn -> added
(** Nothing yet, at its beginning. *)

val append : t -> [ `W ] Store.txn -> added -> ns:string -> uuid:string -> id:Bson.t -> ?before:string -> what -> added
(** If a part of a transaction is given up, the rest goes on from what there was before that. *)

val of_draft : t -> [ `W ] Store.txn -> t
(** What is added there gets numbers that go on from the state of the draft. *)

val bring : t -> [ `W ] Store.txn -> added -> from:t * [ `W ] Store.txn * added -> added
(** All that was added in a draft, here, where nothing has been added yet. *)

val copy : t -> [ `W ] Store.txn -> entry -> added
(** One that was written elsewhere, with its number and its time. *)

val keep : t -> [ `W ] Store.txn -> reach option -> empty:bool -> added * (unit -> unit)
(** Keeps one from now on, or none, and says how to take that back if the transaction is given up. What an earlier one had is gone,
    for something may have been written since.
    @param empty there are no collections yet, so this one has all from the beginning *)

val follow : t -> [ `W ] Store.txn -> bool -> unit -> unit
(** From now on, or not any more. That is written in the database, too, and it says how to take it back. *)

val count : added -> int
(** How many entries, since the last time that it was sealed, and but for those that were written elsewhere. *)

val latest : t -> Clock.time
(** What is written next gets a later time. This too is only for a transaction that is to be committed now. *)

val seal : t -> [ `W ] Store.txn -> ?session:Bson.t -> ?share:share -> ?time:Clock.time -> added -> added
(** All that was added until now gets its time, and is one transaction for who reads the log. More can be added after that, which is another one, though
    both are committed at once. That is to be done now.
    @param time later than {!latest}, for one that is written into several databases *)

val close : t -> [ `W ] Store.txn -> added -> place
(** Drops old ones, after the last was sealed. *)

val committed : t -> id:int -> place -> unit
(** With what {!close} gave, and the number of the transaction. *)
