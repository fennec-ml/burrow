(* The transaction a fiber is in, and what it has opened in each kind of database so far. *)

type t

val run : (unit -> 'a) -> 'a
val on_commit : (unit -> unit) -> unit
val current : unit -> t option

val touch : t -> Minimongo.t -> unit
(* before the first write to a collection in memory, so that it can go back *)

val in_engine : t -> Burrow.Engine.t -> Burrow.Engine.session
val in_remote : t -> Driver.database -> Driver.raw

val holds : Burrow.Engine.t -> bool
(* whether this fiber's transaction has the write lock of that database *)
