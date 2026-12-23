(* A collection of the engine, where one call here is more than one there. *)

open Burrow

type place = Engine.t * Engine.collection

val write : place -> ?tx:Engine.session -> ordered:bool -> Backend.write list -> Backend.written
(* in one commit *)

val find_and_update :
  place -> ?tx:Engine.session -> sort:Bson.t -> fields:Bson.t -> filters:Bson.t list -> upsert:bool -> after:bool -> Bson.t -> Bson.t -> Bson.t option

val find_and_remove : place -> ?tx:Engine.session -> sort:Bson.t -> fields:Bson.t -> Bson.t -> Bson.t option

val iter : place -> ?tx:Engine.session -> size:int -> Backend.query -> (Bson.t -> unit) -> unit
val iter_aggregate : place -> ?tx:Engine.session -> size:int -> Bson.t list -> (Bson.t -> unit) -> unit
(* some at a time, with nothing held in between *)
