(* A collection of the engine, where one call here is more than one there. *)

open Burrow

type place = Engine.t * Engine.collection

val with_vars : Bson.t option -> (Query.Vars.t -> 'a) -> 'a
(* What a query is given that has this collation. Its functions in JavaScript give back what they have when it is over. *)

val pace : Engine.session option -> (unit -> unit) option
(* For a call that can take long: every two milliseconds others go on. But not in a transaction, where another fiber can belong to the
   same one, and change what is being read. *)

val write : place -> ?tx:Engine.session -> ordered:bool -> ?collation:Bson.t -> Backend.write list -> Backend.written
(* in one commit *)

val find_and_update :
  place -> ?tx:Engine.session -> sort:Bson.t -> fields:Bson.t -> filters:Bson.t list -> upsert:bool -> after:bool -> ?collation:Bson.t -> Bson.t ->
  Bson.t -> Bson.t option

val find_and_remove : place -> ?tx:Engine.session -> sort:Bson.t -> fields:Bson.t -> ?collation:Bson.t -> Bson.t -> Bson.t option

val iter : place -> ?tx:Engine.session -> size:int -> Backend.query -> (Bson.t -> unit) -> unit
val iter_aggregate : place -> ?tx:Engine.session -> size:int -> ?collation:Bson.t -> Bson.t list -> (Bson.t -> unit) -> unit
(* some at a time, with nothing held in between *)
