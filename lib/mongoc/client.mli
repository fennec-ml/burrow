(** Commands to a MongoDB server, over a pool of connections. For what {!Burrow_db} does not have: administration, and the
    commands of a server alone.

    {[
      let c = Client.connect ~sw "mongodb://localhost" in
      Client.run c ~db:"admin" [ ("setParameter", Bson.int 1); ("notablescan", Bson.bool true) ]
    ]} *)

type t

exception Unreachable of { why : string; maybe_done : bool }
(** The server cannot be reached, or the connection broke. With [maybe_done] it may have done what was asked: a write that was sent, and whose answer
    never came. *)

val connect : sw:Eio.Switch.t -> string -> t
(** Returns before there is a connection, which the first command waits for. For an address with [+srv] it asks which servers that is.
    Raises [Invalid_argument] for an address with a mistake.
    @raise Unreachable if nobody knows an address with [+srv] *)

val run : t -> db:string -> (string * Bson.t) list -> Bson.t
(** The answer to one command. The first field is its name.
    @raise Burrow_core.Query.Refused.Refused with the number that the server gives, also for the first write of several that it refused *)

(**/**)

(** {2 For the driver} *)

exception Try_again of exn
(** From an operation in a transaction, or its commit: the server gave up on the transaction because another one was in the way,
    and it can work the next time. Then {!Burrow_db.transaction} does all of it again. *)

val misfit : Bson.t -> string
(** What the [errInfo] of a server says of a document that a validator does not take, as it stands behind the message. *)

type kind = Raw.kind =
  | Plain  (** to the primary, as it is *)
  | Read  (** to where the address says that reads go. Sent again, if the connection broke *)
  | Primary  (** the same, but to the primary: for what a collection is, and not what is in it. So the answer does not count for {!val-time} *)
  | Write  (** with the write concern of the address *)
  | Once
      (** the same, for what the server does once however often it comes: a write to one document each. Sent again, if the
          connection broke *)
  | News
      (** to open a change stream, and to read from it. It waits for its answer most of the time, and so has a connection of its own, one
          more than [maxPoolSize] *)

type way
(** Where a command goes: through any connection, or the one of a transaction or a cursor. *)

val any : t -> way

val ask : way -> kind -> db:string -> (string * Bson.t) list -> Bson.t
(** Of several writes, what was refused is in the answer and not raised. *)

val ask_there : way -> kind -> db:string -> (string * Bson.t) list -> Bson.t * way option
(** Also the way to the rest, if the answer has only the beginning of what a cursor finds. It is good for one [getMore], whose answer
    comes with the next one, or for {!leave}. *)

val send : way -> kind -> db:string -> string -> Bson.t * way option
(** The same with an encoded command. *)

val leave : way -> unit
(** The rest is not wanted. *)

val read : ?size:int -> db:string -> Bson.t * way option -> (Bson.t list -> unit) -> unit
(** From such an answer on, all batches of a cursor, [size] documents at a time or as many as fit. *)

val all : way -> kind -> db:string -> (string * Bson.t) list -> Bson.t list
(** All documents of a command that opens a cursor. *)

val batches : way -> kind -> db:string -> size:int -> (string * Bson.t) list -> (Bson.t list -> unit) -> unit
(** The same, [size] at a time. *)

val cursor : Bson.t -> string -> int64 * Bson.t list * string
(** From an answer: which cursor, 0 if it is at its end, the documents in [firstBatch] or [nextBatch], and its collection as
    [getMore] wants it. *)

(** {3 Looking into an answer} *)

val number : Bson.t -> string -> int
(** 0 if there is none. *)

val list : Bson.t -> string -> Bson.t list
val refusal : Bson.t -> exn
(** From a [code] and an [errmsg]. *)

(** {3 Transactions} *)

type transaction

val begin_ : t -> transaction
val within : transaction -> way

val commit : transaction -> Bson.t
(** Ends it, also if this raises. *)

val abort : transaction -> unit

type time = int
(** Of the server. What happens later has a higher one. *)

val never : time
(** Before all others. A server that is not in a replica set says no other. *)

val time : t -> time
(** The latest that the server told of. What this program has read was written by then, a write of its own that was answered is not later, and
    nor is the beginning of a change stream. *)

val stamp : Bson.t -> string -> time
(** From a field with a [Timestamp]. For a write it is [operationTime] in the answer. *)

val told : Bson.t -> time
(** Up to when somebody with this answer knows of everything: of what they have read, or what they have to read beside the new change stream. *)

val time_of_token : Bson.t option -> time
(** Of the last event before it. *)

val timestamp : time -> Bson.t
val moment : int -> int -> time
(** Of these seconds, and which one it was in that second. *)
