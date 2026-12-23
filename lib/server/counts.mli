(** How much was asked of a server, as [serverStatus] tells it. *)

type t
type kind = Insert | Query | Update | Delete | Getmore | Command

val create : unit -> t
val add : t -> kind -> int -> unit

val received : t -> int -> unit
(** A message of so many bytes. *)

val sent : t -> int -> unit

val turn_away : t -> unit
(** A connection, for there are too many. *)

val turned_away : t -> int

val bson : t -> Bson.t
val traffic : t -> Bson.t
