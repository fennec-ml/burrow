(** States of databases that clients go on reading from while others write.

    {[
      let state = Snapshots.take snapshots (Some shop) None in
      Snapshots.reading snapshots state (fun () -> Engine.find shop ?tx:(Snapshots.tx state) orders selector)
    ]}

    Who reads with the level [snapshot] is told the time of what was seen, and gets the same again by asking for that time. MongoDB
    keeps what was for five minutes. Here the file of a database grows with all that is written as long as somebody may still
    ask for a state of it, so one that nobody has asked for during a minute is given up earlier.

    A state is of one database. Of another one, what was at the same time can be read if nothing was written there since. *)

open Burrow

type t

val none : unit -> t

type state

val check_time : string -> Clock.time -> now:Clock.time -> unit
(** Of the field with this name in a read concern.
    @raise Query.Refused.Refused (72) for none, and for one that is yet to come *)

val take : t -> Engine.t option -> Clock.time option -> state
(** What is in the database now, or was at that time; there is nothing in one that does not exist.
    @raise Query.Refused.Refused (239) if it is not known any more, and (72) for a time that is yet to come *)

val time : state -> Clock.time
val engine : state -> Engine.t option

val tx : state -> Engine.session option
(** To read it in. *)

val reading : t -> state -> (unit -> 'a) -> 'a
(** It stays there until the function returns.
    @raise Query.Refused.Refused (239) if it was given up before *)

val expire : t -> in_use:state list -> unit
(** Gives up those older than five minutes, and those that nobody has asked for during a minute, unless a cursor has them [in_use]. *)

val end_all : t -> unit
