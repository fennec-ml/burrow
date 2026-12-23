(** Writes that are sent twice, because their answer was lost on the way, are done once.

    What the last numbered write of a session did is written down in its database, together with what it wrote: so it is known
    after a crash too, and kept for as long as a session lasts. *)

open Burrow

type result = { n : int; modified : int; upserted : Bson.t option }
(** Of one statement of a command. *)

type run
type what = Statements of run list | Answer of Bson.t  (** of a [findAndModify] *) | Transaction  (** was committed *)

val find : run list -> int -> result option
val add : run list -> int -> result -> run list
(** The statement with this number has been done. *)

val remember : Engine.t -> Engine.session -> session:string -> int64 -> what -> unit

val look : Engine.t -> ?tx:Engine.session -> session:string -> unit -> (int64 * what) option
(** The last number of the session, and what it was. *)

val forget_old : Engine.t -> unit
