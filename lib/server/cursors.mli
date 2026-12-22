(** The results that clients have not read to their end. They belong to the server and not to a connection, for a driver goes
    on reading through any of its connections. *)

type source =
  | Query of Burrow.Engine.cursor
  | Results of { mutable rest : Bson.t list }
  | Changes of Changes.t

type cursor = private {
  id : int64;
  ns : string;
  user : string option;
  source : source;
  mutable used : float;
  mutable busy : bool;
}

type t

val create : unit -> t

val add : t -> ns:string -> user:string option -> source -> int64
(** Also forgets those that nobody asked for in ten minutes. *)

val find : t -> user:string option -> int64 -> cursor option
(** Of this user. *)

val using : t -> user:string option -> int64 -> (cursor -> 'a) -> 'a
(** @raise Query.Refused.Refused if there is none, or it is in use *)

val remove : t -> cursor -> unit
