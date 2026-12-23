(** How much there is: [collStats], [dbStats], [dataSize]. *)

open Burrow

type t = { documents : int; bytes : int; indexes : (string * int) list }

val nothing : t
val of_ : Engine.t -> Engine.collection -> t
val of_collection : ?scale:int -> t -> (string * Bson.t) list

(** {1 Commands} *)

val collection_fields : (string * Fields.kind) list
val collection : Ask.t -> Answer.t
val data_fields : (string * Fields.kind) list
val data : Ask.t -> Answer.t
val database_fields : (string * Fields.kind) list
val database : Ask.t -> Answer.t
