(** A transaction of a client.

    MongoDB has one writer for each document, and Burrow one for a database. A client may take its time between two
    statements, and must not keep the program and all others from writing meanwhile. So a transaction

    - reads from a snapshot until it writes, which stops no one;
    - has the writer from then on, as long as nobody else waits for it;
    - is set aside if somebody does while its client thinks: what it wrote is taken back, and done again before the next
      statement or the commit.

    Whenever it goes on from another state of the database than before, all its statements are done again first, and their
    answers have to be the same. So what a client was told holds when its transaction is committed: it is as if all of it
    happened at that moment. If not, the client is told that others were faster (112), with the label that makes drivers begin
    anew. *)

open Burrow

type way
(** To the writer of one database. There must be one value for all transactions of a database. *)

val way : patience:(unit -> float) -> string -> Engine.t -> way
(** @param patience how many seconds a transaction waits for its turn before its client is told to try again *)

type t

val start : unit -> t
val began : t -> float

val is_over : t -> bool
(** Committed, aborted, or given up because a statement of it failed. *)

type place = { tx : Engine.session; running : Running.t; made : Made.t; now : Bson.t  (** the value of [$$NOW] *) }
(** Where a statement does its work. *)

val run : sw:Eio.Switch.t -> t -> way -> Running.t -> writes:bool -> size:int -> (place -> Answer.t) -> Answer.t
(** One statement, which may be done several times and is to depend on nothing but its place. If it fails the transaction is
    over.
    @param size the bytes that it holds *)

val commit : sw:Eio.Switch.t -> t -> Running.t -> by:Bson.t -> note:(Engine.t -> Engine.session -> unit) -> unit
(** @param note may write something along with it. It is not called for a transaction that only read
    @raise Answer.Failed if others were faster, and then nothing of it is written *)

val abort : t -> string -> unit
(** At any time, by anyone. A statement that is under way ends with this error. *)

val where : t -> way option
(** The database that it is in, once a statement was about one. *)
