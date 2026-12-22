(** Live queries on a server. All those of a database share one change stream, however many there are, and with it one connection.
    A change stream needs a replica set; one server alone can be one. *)

type t

val create : sw:Eio.Switch.t -> Client.t -> db:string -> t
(** Costs nothing until something is observed. *)

val observe :
  t ->
  string ->
  Backend.query ->
  find:(Backend.query -> Bson.t list) ->
  added:(string -> Bson.t -> unit) ->
  changed:(string -> Bson.t -> string list -> unit) ->
  removed:(string -> unit) ->
  Backend.handle
(** [find] reads from the primary.
    @raise Query.Refused.Refused also if the server is not in a replica set *)

val wrote : t -> string -> unit
(** This program just changed something in that collection, and the server has answered. *)

val fence : t -> string -> (unit -> unit) -> unit
(** Runs this once the observers of that collection know of everything that this program wrote to it before. *)
