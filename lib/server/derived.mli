(** Collections that are kept nowhere, for what they show is known already: [system.views], which there is as soon as there is a view, and
    [local.oplog.rs], the log of a replica set, see {!Oplog_reader}. *)

open Burrow

val names : Ask.t -> string list

val described : Ask.t -> string -> (string * Bson.t) list
(** What [listCollections] says of one. *)

val sizes : Ask.t -> string -> (Kind.t * Engine.sizes) option
(** What [collStats] and others say of the one with this name, if there is such a one. *)

val find :
  Ask.t -> ?vars:Query.Expr.vars -> string -> sort:Bson.t -> ?skip:int -> ?limit:int -> fields:Bson.t -> Bson.t -> Cursors.source
(** Those that match a selector: none if there is no such collection. The log can be followed with a tailable cursor. *)

val all : Ask.t -> ?vars:Query.Expr.vars -> string -> Bson.t list -> Bson.t list
(** What stages make of them: nothing if there is no such collection. *)

val documents : Ask.t -> string -> Bson.t list -> Bson.t Seq.t
(** What these stages have to read. *)

val drop : Ask.t -> string -> unit
(** Without [system.views] there are no views.
    @raise Query.Refused.Refused (5255000) for the log *)
