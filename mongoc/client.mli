(** Commands to a MongoDB server, over a pool of connections. For what {!Burrow_db} does not have: administration, and the
    commands of a server alone.

    {[
      let c = Client.connect ~sw "mongodb://localhost" in
      Client.run c ~db:"admin" [ ("setParameter", Bson.int 1); ("notablescan", Bson.bool true) ]
    ]} *)

type t

exception Unreachable of string
(** There is no server, the way there broke, or it does not let us in. *)

val connect : sw:Eio.Switch.t -> string -> t
(** Returns before there is a connection, which the first command waits for.
    @raise Invalid_argument for an address with a mistake *)

val run : t -> db:string -> (string * Bson.t) list -> Bson.t
(** The answer to one command. The first field is its name.
    @raise Query.Refused.Refused with the number that the server gives, also for the first write of several that it refused *)

(** {2 For the driver} *)

type kind = Raw.kind =
  | Plain  (** to the primary *)
  | Read  (** to where the address says that reads go *)
  | Write

type way
(** Where a command goes: through any connection, or through the one of a transaction. *)

val any : t -> way
val ask : way -> kind -> db:string -> (string * Bson.t) list -> Bson.t

val all : way -> kind -> db:string -> (string * Bson.t) list -> Bson.t list
(** All documents of a command that opens a cursor. *)

val batches : way -> kind -> db:string -> size:int -> (string * Bson.t) list -> (Bson.t list -> unit) -> unit
(** The same, [size] at a time. *)

val cursor : Bson.t -> string -> int64 * Bson.t list * string
(** From an answer: which cursor, 0 if it is at its end, the documents in [firstBatch] or [nextBatch], and its collection as
    [getMore] wants it. *)

type transaction

val begin_ : t -> transaction
val within : transaction -> way

val commit : transaction -> unit
(** Ends it, also if this raises. *)

val abort : transaction -> unit

val on_connection : t -> (way -> 'a) -> 'a
(** One connection and one session for several commands, as a cursor needs it. *)

val time : t -> int
(** The latest state of the server that it told of: what was written by then is seen by who reads from now on, and a write of ours
    that was answered is not later. 0 if the server does not say, being alone. *)

val stamp : Bson.t -> int
(** Such a time from a [Timestamp]. *)
