(** What was committed, by this process or another one, and who hears of it once it is sure, which means on the disk: change streams
    and whoever else waits, and live queries.

    Of what this process writes it knows the changes, unless they are too many. All else it finds out from two states of the
    database: the one that everybody here has heard of, which it keeps as long as somebody observes, and the new one. Their
    documents are the same wherever the two share the pages of the file.

    {[
      (* with the lock of whoever writes *)
      let known = Commits.add commits { id; place } touched in
      (* without it *)
      let news = if known then Commits.confirm commits id else Commits.catch_up commits ~newest:(fun () -> Snapshot.take store) in
      List.iter Fanout.pump news
    ]} *)

type t

type state = { id : int;  (** the number of the transaction *) place : Oplog.place  (** where the log ends *) }

type news = Live.news Fanout.t list
(** For live queries. It is on its way to them once these are pumped, which has to be done outside of all locks. *)

val make : bell:Bell.t -> Store.t -> Catalog.t -> Oplog.t -> t
(** @param bell of the whole database, which is rung for every commit, while those of the collections are for what is about them *)

val add : t -> state -> (Catalog.collection * Live.written list option) list -> bool
(** One that this process has committed just now, with what it has touched. [false] if others have written before it, and not all
    of that is known, or if that could not be looked at now. *)

val confirm : t -> int -> news
(** Waits until the transaction with this number is on the disk, and wakes those that wait for something in it. *)

val catch_up : t -> newest:(unit -> Snapshot.t) -> news
(** Looks whether there is something that is not known here, and does the same for that.
    @param newest the newest state, with the catalog in memory being the one that it has *)

val sure : t -> state
(** The last state that is on the disk and known here. *)

val nothing_since : t -> Catalog.collection -> int -> bool
(** Whether the log has nothing about this collection behind this entry, as far as it is {!sure}. *)

(** {2 The disk}

    With [Relaxed] it gets what is {!sure} some time later, or when somebody waits for it. *)

val sync : t -> unit
(** Waits until it has all that was written. *)

val on_disk : t -> Oplog.place
(** As far as somebody has waited for it. Without a wait of its own, so that it can be asked at any time. *)

val wait_for_disk : t -> Oplog.place -> unit
(** Until it has this one. If somebody has waited just now, this gives it 20 milliseconds before it does so again: it is for whoever
    only reads what others write, and with many of them the disk has several times as much to take otherwise. *)

(** {2 Observing} *)

val observe : t -> newest:(unit -> Snapshot.t) -> news
(** Somebody does, from now on. *)

val read : t -> Catalog.collection -> ([ `R ] Store.txn -> 'a) -> 'a
(** In the state that is known here, for whoever observes the collection, and will hear of what changes after it. *)

val from_now : t -> Catalog.collection -> unit
(** For one who has read nothing, and hears of what changes from now on. *)

val leave : t -> Catalog.collection -> unit
(** One who has observed this collection does not any more. *)
