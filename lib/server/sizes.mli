(** How much there is: [collStats], [dbStats], [dataSize]. *)

type t = { kind : Burrow.Kind.t; sizes : Burrow.Engine.sizes }

val of_ : Ask.t -> string -> t option
(** Of a collection, if it is there. *)

val scale : Bson.t -> int
(** The option of this name, by which sizes are divided. *)

val of_collection : ?scale:int -> t option -> (string * Bson.t) list
(** As [collStats] and [$collStats] tell it. *)

(** {1 Commands} *)

val collection_fields : (string * Fields.kind) list
val collection : Ask.t -> Answer.t
val data_fields : (string * Fields.kind) list
val data : Ask.t -> Answer.t
val database_fields : (string * Fields.kind) list
val database : Ask.t -> Answer.t
