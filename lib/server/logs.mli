(** The logs of several databases, read as one in the order of their times.

    {[
      let logs = Logs.read ~docs:100 (Logs.joined [] (Databases.all databases) ~at:(fun engine -> Engine.oplog_last engine)) in
      let rec tell () = match Logs.next logs with Some ({ db; _ }, entry) -> print db entry; tell () | None -> () in
      tell ()
    ]} *)

open Burrow

type source = { db : string; engine : Engine.t; mutable at : Oplog.place  (** up to where its log is done with *) }

val joined : source list -> (string * Engine.t) list -> at:(Engine.t -> Oplog.place) -> source list
(** These, and those of the databases that are not among them, which begin [at] a place. *)

type t
(** What there is at one moment. *)

val read : ?now:Clock.time -> ?of_:(source -> Engine.collection option) -> ?durable:bool -> docs:int -> source list -> t
(** @param of_ gives only what is of this collection, and all that is of the catalog
    @param durable waits until the entries are on the disk, as {!Engine.oplog_read} does. Change streams in MongoDB do, and who follows the
    log itself does not
    @param docs so many are read at first, and more later *)

val settled : t -> Clock.time
(** What is later than this is not told yet, for another log may still get something that is earlier. *)

val peek : ?pace:(unit -> unit) -> t -> (source * Oplog.entry) option
(** The earliest that is not done with. *)

val next : ?pace:(unit -> unit) -> t -> (source * Oplog.entry) option
(** The same, and it is done with. Two databases have the same time by the greatest chance only, and then they are in the order in
    which they were given.
    @raise Query.Refused.Refused (136) if it is not kept any more *)
