(** One database, wherever it is: the address decides, the code stays the same.

    {[
      Eio.Switch.run @@ fun sw ->
      let db = Burrow_db.connect ~sw "burrow:///var/lib/app/main" in
      let tasks = Burrow_db.collection db "tasks" in
      ignore (Burrow_db.insert tasks (Bson.doc [ ("title", Bson.str "dig") ]));
      Burrow_db.count tasks (Bson.doc [])
    ]}

    [burrow://] is on the disk of this process, [:memory:] is for tests, and [mongodb://] a server, through [burrow-mongoc].
    {!Burrow_core.Url} has all addresses. *)

type t

val connect : sw:Eio.Switch.t -> ?net:_ Eio.Net.t -> string -> t
(** Opens it for as long as [sw] lives. An address with a host and port, [burrow://ops:secret@127.0.0.1:27017/var/lib/app/main],
    also lets mongosh in there, and that takes [net].
    @raise Invalid_argument if the address has a mistake *)

val connect_to : sw:Eio.Switch.t -> ?net:_ Eio.Net.t -> Burrow_core.Url.t -> t

val from_env : sw:Eio.Switch.t -> ?net:_ Eio.Net.t -> unit -> t
(** {!connect} to the address in [MONGO_URL].
    @raise Failure if it is not set. There is no default: a program that forgot it must not start on an empty database. *)

val in_memory : unit -> t
(** A new, empty one. *)

val embedded : Burrow.Engine.t -> t
(** An engine the program already opened. *)

type collection

val collection : t -> string -> collection
(** Nothing is written for a new one before its first document. *)

include Burrow_core.Backend.S with type collection := collection
(** A document without an [_id] gets a string, whatever the database, that of an upsert too. *)

(** {1 Transactions} *)

val transaction : (unit -> 'a) -> 'a
(** What it writes is there when it returns and gone if it raises. It reads its own writes, and nobody else sees them before. A
    transaction in a transaction is part of the outer one.
    {[
      Burrow_db.transaction (fun () ->
          ignore (Burrow_db.update stock ~multi:false ~upsert:false item take_one);
          Burrow_db.insert orders order)
    ]}
    On disk they run one after another, so keep them short. On a server, and in memory, they run at the same time, and one can come in
    the way of another. Then its function runs again, and what it wrote before is gone: anything else it does belongs into
    {!on_commit}.

    What is refused in it is the end of it, as on a server: even if the function catches that, nothing is written, and
    [transaction] raises it again. What may be there already is therefore looked for, or written by an upsert.

    Indexes and validators made in it are part of it too, except on a server, which cannot do that: there they are made first, and
    the function runs again. *)

val on_commit : (unit -> unit) -> unit
(** Runs this after the outermost transaction has committed, never if it rolls back; at once outside a transaction. For what cannot
    be taken back, like sending a mail. If it raises, the others still run. *)

val in_transaction : unit -> bool
(** Whether what this fiber writes now is part of one. *)

(** {1 Files}

    Of any size. {!Burrow_core.Gridfs} describes them. *)

module Files : sig
  type t

  val bucket : ?name:string -> ?chunk_size:int -> (string -> collection) -> t
  (** [Files.bucket (Burrow_db.collection db)] *)

  val put : t -> ?filename:string -> ?metadata:Burrow_core.Bson.t -> string -> string
  val write : t -> ?filename:string -> ?metadata:Burrow_core.Bson.t -> (unit -> string option) -> string
  val get : t -> string -> string option
  val read : t -> ?from:int -> ?length:int -> string -> (string -> unit) -> bool
  val stat : t -> string -> Burrow_core.Bson.t option
  val named : t -> string -> Burrow_core.Bson.t option
  val all : t -> Burrow_core.Bson.t list
  val remove : t -> string -> unit
end

(** For a package that provides [mongodb://]. *)
module Driver = Driver
