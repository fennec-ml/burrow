(** Live queries on a server. All those of a database share one change stream, however many there are, and with it one connection.
    A change stream needs a replica set; one server alone can be one. *)

type t

val create : sw:Eio.Switch.t -> Client.t -> db:string -> t
(** Costs nothing until something is observed. *)

val observe :
  t -> string -> collation:(unit -> Query.Collation.t option) -> command:(Backend.query -> (string * Bson.t) list) -> ?settled:(unit -> unit) -> Backend.query ->
  (Observer.move -> unit) -> unit -> unit
(** [command] is the one that finds what a query asks for, and [collation] asks for the default one of the collection, which a query
    has that says none. What fails later is tried again until it succeeds. [settled] is as in [Live.observe].
    @raise Client.Unreachable
    @raise Query.Refused.Refused also if the server is not in a replica set *)

val latest : t -> (string * Bson.t) list -> Bson.t list
(** The documents that a command finds, as of now or as of the latest that anybody was told of, if that is later.
    @raise Client.Unreachable
    @raise Query.Refused.Refused *)

val watch : t -> string -> (Backend.change -> unit) -> unit -> unit
(** Tells of each change from now on. *)

val wrote : t -> string -> at:Client.time -> unit
(** This program has changed something in that collection. The time is in the server's answer. *)

val fence : t -> string -> (unit -> unit) -> unit
(** Runs this once the observers of that collection know of everything that this program wrote to it before. *)
