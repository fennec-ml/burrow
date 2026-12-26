(** In the place of [$score], which is not in this package. *)

type t

val read : ?vars:Vars.t -> ?late:bool -> Bson.t -> t
(** @raise Refused.Refused *)

val flow : t -> Flow.stage
val is_of_each : t -> bool
val each : t -> Bson.t -> Bson.t

val without : string -> 'a
(** Says that a stage is not there. *)
