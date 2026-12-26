(* The transaction a fiber is in, and what it has opened in each kind of database so far. *)

type t

val run : (unit -> 'a) -> 'a
val outside : t -> string -> (unit -> unit) -> unit
(** Does on the server what cannot be part of this transaction, once, by its name, and begins the transaction again. *)

val on_commit : (unit -> unit) -> unit
val current : unit -> t option

val scheduled : unit -> bool
(* whether there are fibers at all, which a plain unit test has none of *)

val step : t -> (unit -> 'a) -> 'a
(* One operation in it. If that is refused, all later ones are, and so is the transaction. *)

val in_memory : t -> Minimongo.t -> Minimongo.t
(* the collection as the transaction sees it, for all that reads or writes *)

val in_engine : t -> Burrow.Engine.t -> Burrow.Engine.session
val in_remote : t -> Burrow_mongoc.Driver.database -> Burrow_mongoc.Driver.session
