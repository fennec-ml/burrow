(** [create], with all its options: views, capped and clustered collections, time series, and what documents have to be. *)

open Burrow

val fields : (string * Fields.kind) list
val create : Ask.t -> Answer.t

val copy : Engine.t -> tx:Engine.session -> Engine.collection -> ?kind:Kind.t -> string -> Engine.collection
(** A new one with this name and the options of another, which may be in another database. It has no documents yet, and no indexes. *)

(** {1 Time series, which [$out] makes as well} *)

val series_fields : Fields.t

val series : Ask.t -> string -> Bson.t -> Bson.t -> Kind.t
(** From all the options, and what [timeseries] is among them.
    @raise Query.Refused.Refused *)

(** {1 What changing one needs as well} *)

val validation_fields : (string * Fields.kind) list

val check_levels : Ask.t -> unit
(** That [validationLevel] and [validationAction] are such ones.
    @raise Query.Refused.Refused *)

val check_view : Ask.t -> ?collation:Query.Collation.t -> string -> Kind.view -> unit
(** Whether the view with this name can be this one.
    @raise Query.Refused.Refused *)

val images_fields : Fields.t

val check_images : Ask.t -> unit
(** @raise Query.Refused.Refused (72) for a command that asks to keep documents as they were before each change, where that cannot be *)

