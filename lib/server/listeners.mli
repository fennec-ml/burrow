(** Which entries of a log are for which of the change streams that wait for more. What was written is read once for all of them, and
    finds those that it is for as live queries are found: by the value that they ask for. So a write costs about the same however many
    streams there are, and only those wake up that hear something.

    {[
      let one = Listeners.join listeners ~collection:(Some "orders") Change_event.usual stages in
      let source = { Logs.db = "shop"; engine; at; way = Listeners.hear one ~db:"shop" engine } in
      let first = Listeners.await one ~seconds:1. (fun () -> Logs.next (Logs.read ~docs:100 [ source ])) in
      Listeners.leave one;
      first
    ]}

    A listener is told the numbers of its entries, and reads them when it wants to. For one that is slow they are kept in a hundred
    parts of the log at most, which it looks through by itself. And one that has been away for long is not told any more until it comes
    again, and then it looks by itself for what it has missed. *)

type t
(** All of a server. *)

type listener

val make : ?patience:float -> sw:Eio.Switch.t -> unit -> t
(** A fiber of the switch reads a log as long as somebody listens to it.
    @param patience for so many seconds one can be away, which is a minute if nothing is said *)

val join : t -> collection:string option -> Change_event.options -> Change_stages.t -> listener
(** One who wants to hear of this collection, or of all, if the stages let the event pass that the options make of an entry. Some that
    they do not let pass come as well. *)

val hear : listener -> db:string -> Burrow.Engine.t -> Logs.way
(** To read what is for this one in the log of the database. It is all on the disk, for a change stream tells nothing that could be lost. *)

val present : listener -> (unit -> 'a) -> 'a
(** To read is to be done in this: as long as it takes, the listener is not away. *)

val await : listener -> seconds:float -> (unit -> 'a option) -> 'a option
(** Looks, and again whenever there is something for this one, until there is something or so much time has passed. *)

val wake : listener -> unit
(** It looks once more, if it waits. *)

val leave : listener -> unit

val listening : t -> int
(** How many are told of what is written, which one can be in several databases. *)
