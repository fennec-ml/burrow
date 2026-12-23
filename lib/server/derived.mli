(** Collections that are kept nowhere, for what they show is known already: [system.views], which there is as soon as there is a view. *)

val names : Ask.t -> string list

val described : Ask.t -> (string * Bson.t) list
(** What [listCollections] says of one. *)

val documents : Ask.t -> string -> Bson.t list option
(** Those of the one with this name, if there is such a one. *)

val find : Ask.t -> ?vars:Query.Expr.vars -> string -> Bson.t list -> Bson.t list option
(** What stages make of them. *)

val drop : Ask.t -> string -> unit
(** Without [system.views] there are no views. *)
