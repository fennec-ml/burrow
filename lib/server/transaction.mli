(** A transaction of a client.

    It has a draft of each database that it uses ({!Burrow.Engine.draft}), and its statements are the ordinary ones, done there. So it sees the
    moment of its first statement and what it has written itself, holds up nobody, and is not held up. Who comes second to change something is told so
    at once (112), and then that transaction is over. Drivers begin it anew.

    {[
      let running = Running.start () and all = Transaction.none ~bytes:1_000_000_000 ~databases:(fun () -> Databases.opened dbs) in
      let t = Transaction.start all ~over:(fun ~committed -> print_endline (if committed then "done" else "given up")) in
      let insert () =
        let shop = Transaction.engine t "shop" (fun () -> Databases.get dbs "shop") in
        ignore (Engine.insert shop (Engine.collection shop "orders") (Bson.doc [ ("n", Bson.int 1) ]));
        Answer.values []
      in
      ignore (Transaction.run t running insert);
      Transaction.commit t running ~by:(Bson.doc []) ~note:(fun _ _ -> ())
    ]} *)

open Burrow

type all
(** Those that are open. *)

val none : bytes:int -> databases:(unit -> (string * Engine.t) list) -> all
(** @param bytes of memory that all of them together may take for what they write. Who goes beyond that is refused (388).
    @param databases that are open. What is in them when a transaction begins is kept for it, or what is in those that were used together lately if there
    are more than a few. *)

val opened : all -> Engine.t -> unit
(** To be called with each database that is opened later ({!Burrow.Databases.whenever_opened}), before somebody writes to it. *)

type t

val start : all -> over:(committed:bool -> unit) -> t
(** @param over is called once, whoever has ended it. *)

val began : t -> float

val is_over : t -> bool
(** Committed, aborted, or given up because a statement of it failed. *)

val is_busy : t -> bool
(** With a statement. *)

val engine : t -> string -> (unit -> Engine.t) -> Engine.t
(** The database of this name, as this transaction sees it. The function is asked for it once.
    @raise Query.Refused.Refused (246) if it has changed since this transaction began, and what was in it then was not kept *)

val engine_opt : t -> string -> (unit -> Engine.t option) -> Engine.t option
(** The same, for who does not need it to be there: none if there was no such database when this transaction began. *)

val run : t -> Running.t -> (unit -> Answer.t) -> Answer.t
(** One statement. If it fails the transaction is over. *)

val commit : t -> Running.t -> by:Bson.t -> note:(Engine.t -> Engine.session -> unit) -> unit
(** @param note may write something along with it. It is not called for a transaction that only read
    @raise Query.Refused.Refused (112) if others were faster, and then nothing of it is written *)

val safe_by : t -> string list
(** If all that was written in these databases until it was committed is on the disk, all that it has read and written is there. *)

val abort : t -> string -> unit
(** At any time, by anyone. A statement that is under way ends with this error. *)
