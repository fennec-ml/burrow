(* The transaction a fiber is in, and what it has opened in each kind of database so far. *)

type t

val run : (unit -> 'a) -> 'a
val outside : t -> string -> (unit -> unit) -> unit
(** Does on the server what cannot be part of this transaction, once, by its name, and begins the transaction again. *)

val on_commit : (unit -> unit) -> unit
val current : unit -> t option

val touch : t -> Minimongo.t -> unit
(* before the first write to a collection in memory, so that it can go back *)

val in_engine : t -> Burrow.Engine.t -> Burrow.Engine.session
val in_remote : t -> Driver.database -> Driver.raw
