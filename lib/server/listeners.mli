(** Which entries of a log are for which of the change streams that wait for more. What was written is read once for all of them, and
    finds those that it is for as live queries are found: by the value that they ask for. So a write costs about the same however many
    streams there are, and only those wake up that hear something.

    {[
      let one = Listeners.join listeners ~collection:(Some "orders") Change_event.usual selector in
      let source = { Logs.db = "shop"; engine; at; way = Listeners.hear one ~db:"shop" engine ~behind:at } in
      Listeners.await one ~seconds:1. (fun () -> Logs.next (Logs.read ~docs:100 [ source ]));
      Listeners.leave one
    ]}

    A listener is told the numbers of its entries, and reads them when it wants to. For one that is slow they are kept in a hundred
    parts of the log at most, which it looks through by itself. *)

type t
(** All of a server. *)

type listener

val make : sw:Eio.Switch.t -> t
(** A fiber of the switch reads a log as long as somebody listens to it. *)

val join : t -> collection:string option -> Change_event.options -> Query.Matcher.t -> listener
(** One who wants to hear of this collection, or of all, if the selector lets the event pass that the options make of an entry. He
    also gets some that it does not. *)

val hear : listener -> db:string -> Burrow.Engine.t -> behind:Burrow.Oplog.place -> Logs.way
(** To read what is for him in the log of this database behind that place. It is all on the disk, for a change stream tells
    nothing that could be lost. *)

val await : listener -> seconds:float -> (unit -> 'a option) -> 'a option
(** Looks, and again whenever there is something for him, until there is something or so much time has passed. *)

val leave : listener -> unit
