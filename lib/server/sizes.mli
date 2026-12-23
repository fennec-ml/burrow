(** How much there is: [collStats], [dbStats], [dataSize]. *)

type t = Burrow.Engine.sizes option  (** of a collection, if it is there *)

val of_ : Ask.t -> string -> t

val scale : Bson.t -> int
(** The option of this name, by which sizes are divided. *)

val of_collection : ?scale:int -> t -> (string * Bson.t) list
(** As [collStats] and [$collStats] tell it. *)

(** {1 Commands} *)

val collection_fields : (string * Fields.kind) list
val collection : Ask.t -> Answer.t
val data_fields : (string * Fields.kind) list
val data : Ask.t -> Answer.t
val database_fields : (string * Fields.kind) list
val database : Ask.t -> Answer.t
