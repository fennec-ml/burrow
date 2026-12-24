(** Whether the databases are locked against writes, as [{fsync: 1, lock: true}] does it: then their files can be copied by
    whatever means.

    {[
      Frozen.lock frozen engines;
      (* … the files stay as they are, the program that they belong to waits as well if it wants to write … *)
      ignore (Frozen.unlock frozen)
    ]}

    To copy a database nobody has to be stopped, see {!Burrow.Engine.backup}. *)

open Burrow

type t

val none : unit -> t

val count : t -> int
(** How often it was locked. *)

val lock : t -> Engine.t list -> unit
(** Waits until nobody writes to these. When it is locked already it only counts. *)

val unlock : t -> bool
(** Once for each time that it was locked, and with the last one all can write again. [false] if it is not locked. *)

val wait : t -> Running.t -> unit
(** Until it is not locked, as long as this command does not have to end. *)

val end_ : t -> unit
(** However often it was locked. *)
