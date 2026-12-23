(** A collection that goes into another database, with all that belongs to it. *)

open Burrow

val move : pace:(unit -> unit) -> string * Engine.t * Engine.collection -> into:string * Engine.t * string -> replace:bool -> unit
(** From the database with this name into the other one, where the last string is what it is called from then on. Nobody writes into
    either meanwhile. If the process ends at the wrong moment it is in both, and never in none.
    @param replace the collection that has the name there; without, that is refused (48) *)
