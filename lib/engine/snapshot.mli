(** A state of the database that several use, and that stays until the last of them has let go of it. The file grows meanwhile by
    all that is written.

    {[
      let was = Snapshot.take store in
      write ();
      let now = Snapshot.take store in
      List.concat (List.of_seq (Option.get (Snapshot.between ~was:(was, Some table) ~now:(now, Some table))))
    ]} *)

type t

val take : ?wait:bool -> ?over:(unit -> unit) -> Store.t -> t
(** The newest, see {!Store.begin_read}.
    @param over is called when the last one has let go of it *)

val share : t -> t

val share_if_used : t -> t option
(** For who does not know whether it is still there. *)

val release : t -> unit

val id : t -> int
(** The number of the last transaction in it. *)

val read : t -> ([ `R ] Store.txn -> 'a) -> 'a
(** One at a time, so it must not wait for anything. *)

val between : was:t * Store.db option -> now:t * Store.db option -> (Bson.t option * Bson.t option) list Seq.t option
(** The documents of a table that are not the same in both, as they were and as they are, in the order of their keys and some at a
    time. It is read while it goes on, once, in about the time that the changes took. [None] if there are none. Both have to be
    kept until the end. It can also be two tables that are compared, or one with none.

    What cannot be read any more, in a file that is damaged, counts as not there. *)
