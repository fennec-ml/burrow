(** The logs of several databases, read as one in the order of their times.

    {[
      let logs = Logs.read ~docs:100 (Logs.joined [] (Databases.all databases) (Logs.whole ~at:Engine.oplog_last)) in
      let rec tell () = match Logs.next logs with Some ({ db; _ }, entry) -> print db entry; tell () | None -> () in
      tell ()
    ]} *)

open Burrow

(** How a log is read: all of it, or what is for one {!Listeners.listener}. *)
type way = {
  last : after:int -> until:Clock.time -> Oplog.place;
      (** How far whoever has got this far can read by now. All that is there until this time is before it, for another log has something later. *)
  read : after:int -> upto:Oplog.place -> bytes:int -> int -> (Oplog.entry list * Oplog.place) option;  (** as {!Engine.oplog_read} *)
}

type source = { db : string; engine : Engine.t; way : way; mutable at : Oplog.place  (** up to where its log is done with *) }

val whole : at:(Engine.t -> Oplog.place) -> string -> Engine.t -> source
(** The log of the database with this name, all of it from a place on. *)

val joined : source list -> (string * Engine.t) list -> (string -> Engine.t -> source) -> source list
(** These, and those of the databases that are not among them, all in the order of their names. *)

type t
(** What there is at one moment. *)

val read : ?now:Clock.time -> docs:int -> source list -> t
(** @param docs so many are read at first, and more later *)

val peek : ?pace:(unit -> unit) -> t -> (source * Oplog.entry) option
(** The earliest that is not done with. If another log has something that is earlier and just being written, or on its way to the disk, this waits
    for it. *)

val next : ?pace:(unit -> unit) -> t -> (source * Oplog.entry) option
(** The same, and it is done with. If two databases have the same time they are in the order of their names.
    @raise Query.Refused.Refused (136) if it is not kept any more *)

val told : t -> Clock.time
(** When there is no {!next}: all that has this time or an earlier one is done with, and nothing like that can come any more. *)

val latest : t -> Clock.time
(** When the last of what is done with was written. *)
