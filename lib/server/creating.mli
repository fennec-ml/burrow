(** [create], with all its options: views, capped and clustered collections, time series, and what documents have to be. *)

open Burrow

val fields : (string * Fields.kind) list
val create : Ask.t -> Answer.t

(** {1 What changing one needs as well} *)

val validation_fields : (string * Fields.kind) list

val check_levels : Ask.t -> unit
(** That [validationLevel] and [validationAction] are such ones.
    @raise Query.Refused.Refused *)

val check_view : Ask.t -> string -> Kind.view -> unit
(** Whether the view with this name can be this one.
    @raise Query.Refused.Refused *)

val without_images : Bson.t -> unit
(** Burrow does not keep how a document was before a change.
    @raise Query.Refused.Refused if they are asked for *)

val not_of_the_system : Ask.t -> string -> unit
