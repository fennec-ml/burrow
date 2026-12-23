(** Live queries on a server. All those of a database share one change stream, however many there are, and with it one connection.
    A change stream needs a replica set; one server alone can be one. *)

type t

val create : sw:Eio.Switch.t -> Client.t -> db:string -> t
(** Costs nothing until something is observed. *)

val observe :
  t ->
  string ->
  Backend.query ->
  command:(Backend.query -> (string * Bson.t) list) ->
  added:(string -> Bson.t -> unit) ->
  changed:(string -> Bson.t -> string list -> unit) ->
  removed:(string -> unit) ->
  Backend.handle
(** [command] is the one that finds what is observed. What fails later is tried again until it succeeds.
    @raise Client.Unreachable
    @raise Query.Refused.Refused also if the server is not in a replica set *)

val watch : t -> string -> (Backend.change -> unit) -> Backend.handle
(** Tells of each change from now on. *)

val wrote : t -> string -> at:Client.time -> unit
(** This program has changed something in that collection. The time is in the server's answer. *)

val fence : t -> string -> (unit -> unit) -> unit
(** Runs this once the observers of that collection know of everything that this program wrote to it before. *)
