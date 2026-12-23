(** What all connections of an endpoint share. *)

open Burrow

type login = { user : string; credential : Scram.credential; roles : Role.t list }

type t = {
  sw : Eio.Switch.t;
  databases : Databases.t;
  read_only : bool;
  max_message_bytes : int;
  most_connections : int;
  logins : login list;  (** if there is none, everybody may do everything *)
  secret : string;  (** makes up an answer for a user that there is not *)
  replica_set : Replica_set.t option;
  failing : Failing.t option;  (** if clients may ask for errors *)
  peers : (int, Peer.t) Hashtbl.t;  (** by their numbers *)
  cursors : Cursors.t;
  sessions : Session.all;
  ways : (string, Transaction.way) Hashtbl.t;
  counts : Counts.t;
}

val make :
  sw:Eio.Switch.t -> read_only:bool -> max_message_bytes:int -> most_connections:int -> logins:login list -> ?replica_set:Replica_set.t ->
  test_commands:bool -> Databases.t -> t

(** {1 Databases} *)

val find : t -> string -> Engine.t option
(** To ask for a database does not make it.
    @raise Query.Refused.Refused (73) if none can have this name *)

val get : t -> string -> Engine.t
val way : t -> string -> Transaction.way
val each_database : t -> (Engine.t -> unit) -> unit

(** {1 What ends} *)

val end_session : t -> string -> unit
(** With its transaction and its cursors. *)

val look_after : t -> unit
(** Ends sessions, transactions and cursors that nobody uses, and connections that do not take what they are sent, as long as
    the switch lives. *)
