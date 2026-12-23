(** What someone has to be allowed for what they ask: an action, and what it is done to.

    {[
      if not (Need.is_met ask (Need.at "shop" "orders" "find")) then refuse ask
    ]} *)

type t =
  | On_cluster of string
  | On_database of { db : string; action : string }  (** to it as a whole, like dropping it or making a user in it *)
  | On_collection of { db : string; name : string; action : string }  (** or with the name [""] to all of the database *)
  | Anything_in of string  (** whatever it is, in this database *)
  | Anything_on of { db : string; name : string }
  | One_of of t list

val at : string -> string -> string -> t
(** The database, the collection and the action. *)

val is_met : Ask.t -> t -> bool
(** Always, where nobody has to log in. *)

(** {1 Who asks} *)

val is_free : Server.t -> bool
(** Nobody has to log in. *)

val rights : Server.t -> Peer.t -> Privilege.rights option
(** [None] if they have to log in first. Whoever comes from this machine can make the first user without that. *)

val allowed_by : Privilege.rights -> t -> bool
