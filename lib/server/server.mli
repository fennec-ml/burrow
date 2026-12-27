(** What all connections of an endpoint share. *)

open Burrow

type t = {
  sw : Eio.Switch.t;
  databases : Databases.t;
  read_only : bool;
  max_message_bytes : int;
  most_connections : int;
  started : float;
  accounts : Accounts.t;
  tuning : Tuning.t;
  secret : string;  (** makes up an answer for a user that there is not *)
  replica_set : Replica_set.t option;
  mutable defaults : Defaults.t;
  topology : Bson.t;  (** the [topologyVersion], by which drivers know that nothing has changed here *)
  failing : Failing.t option;  (** if clients may ask for errors *)
  program : Program.t option;  (** if it is there to be a server and nothing else *)
  peers : (int, Peer.t) Hashtbl.t;  (** by their numbers *)
  cursors : Cursors.t;
  sessions : Session.all;
  snapshots : Snapshots.t;
  transactions : Transaction.all;
  counts : Counts.t;
  metrics : Metrics.t;
  uses : Index_uses.t;
  profiles : Profiles.t;
  listeners : Listeners.t;
  arrivals : Arrivals.t;
  frozen : Frozen.t;
  sweeping : Sweeping.t;
  mutable top : Top.t option;  (** once somebody has asked for it *)
  ending : unit Eio.Promise.t;  (** once it is resolved nobody comes in any more, and connections end after their next answer *)
  end_ : unit Eio.Promise.u;
}

val make :
  sw:Eio.Switch.t -> read_only:bool -> max_message_bytes:int -> most_connections:int -> accounts:Accounts.t -> tuning:Tuning.t ->
  profiling:Profiles.settings -> ?replica_set:Replica_set.t -> ?log:Oplog.reach -> ?program:Program.t -> test_commands:bool -> Databases.t -> t

(** {1 Databases} *)

val find : t -> string -> Engine.t option
(** To ask for a database does not make it.
    @raise Query.Refused.Refused (73) if none can have this name *)

val get : t -> string -> Engine.t

val begin_transaction : t -> string -> unit -> Transaction.t
(** Of the session with this key. *)

val dropped : t -> string -> Engine.t -> unit
(** To be called once there are no collections in it any more. *)

val timed : t -> Top.t
(** The times by collection. The first who asks for them begins with it. *)

(** {1 What ends} *)

val end_sessions : t -> string list -> unit
(** With their transactions and their cursors. *)

val look_after : t -> unusable:(db:string -> why:string -> unit) -> unit
(** Ends sessions, transactions, cursors and snapshots that nobody uses, and connections that do not take what they are sent, as long as
    the switch lives. And it looks into each database once.
    @param unusable hears of those that cannot be opened *)

val interrupt : t -> Running.t -> unit
(** Ends a command that begins, if this server has begun to {!finish}. *)

val finish : t -> unit
(** Ends what is being done for clients, and waits until they have their answers, but no longer than some seconds. *)
