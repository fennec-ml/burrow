(** How much was asked of a server, as [serverStatus] tells it. *)

type t
type kind = Insert | Query | Update | Delete | Getmore | Command

val create : unit -> t
val add : t -> kind -> int -> unit

val received : t -> int -> unit
(** A message of so many bytes. *)

val sent : t -> int -> unit

val refused : t -> unit
(** A command, whatever the reason. *)

val bson : t -> Bson.t
val traffic : t -> Bson.t
val asserts : t -> Bson.t
