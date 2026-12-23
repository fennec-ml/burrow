(** How much was asked of a server, as [serverStatus] tells it. *)

type t
type kind = Insert | Query | Update | Delete | Getmore | Command

val create : unit -> t
val add : t -> kind -> int -> unit
val bson : t -> Bson.t
