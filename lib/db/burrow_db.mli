(** One database, wherever it is: the address decides, the code stays the same.

    {[
      Eio.Switch.run @@ fun sw ->
      let db = Burrow_db.connect ~sw "burrow:///var/lib/app/main" in
      let tasks = Burrow_db.collection db "tasks" in
      ignore (Burrow_db.insert tasks (Bson.doc [ ("title", Bson.str "dig") ]));
      Burrow_db.count tasks (Bson.doc [])
    ]}

    [burrow://] is on the disk of this process, [:memory:] is for tests, and [mongodb://] a MongoDB server: {!Burrow_mongoc} says what such an address can have.
    {!Burrow_core.Url} has all addresses.

    A call can let other fibers go on: while it waits for a server, and on the disk of this process every two milliseconds. In a
    transaction there it does not.

    Every domain and thread of the program can use it. A write needs the domain where the database was opened as well, so that one must not stand still: it
    waits for others with [Eio.Domain_manager.run], and not with [Domain.join]. *)

type t

val connect : sw:Eio.Switch.t -> ?net:_ Eio.Net.t -> string -> t
(** Opens it for as long as [sw] lives. An address with a host and port, [burrow://ops:secret@127.0.0.1:27017/var/lib/app/main],
    also lets mongosh in there, and that takes [net]. A server need not be there yet. Raises [Invalid_argument] if the address has a mistake,
    and [Unix.Unix_error] if the port is taken.
    @raise Burrow_core.Query.Refused.Refused (38) if its files cannot be opened, or another version of Burrow wrote them, and says which and why *)

val connect_to : sw:Eio.Switch.t -> ?net:_ Eio.Net.t -> Burrow_core.Url.t -> t

val from_env : sw:Eio.Switch.t -> ?net:_ Eio.Net.t -> unit -> t
(** {!connect} to the address in [MONGO_URL]. Raises [Failure] if it is not set. There is no default: a program that forgot it must not
    start on an empty database. *)

val in_memory : unit -> t
(** A new, empty one. It needs neither a switch nor [Eio_main.run]. *)

val embedded : Burrow.Engine.t -> t
(** An engine the program already opened. *)

val engine : t -> Burrow.Engine.t option
(** What is behind a database on disk, for what only that has: copies, its log, sizes, and what a query costs. [None] for one in memory or on a server.
    {[
      let db = Burrow_db.connect ~sw "burrow:///var/lib/app/main" in
      Option.iter (fun engine -> Burrow.Engine.backup engine "/backup/monday") (Burrow_db.engine db)
    ]} *)

type collection

val collection : t -> string -> collection
(** Nothing is written for a new one before its first document. *)

val collection_names : t -> string list
(** Those that are there, in the order of the alphabet. On disk and on a server an empty one can be among them. What a transaction has made is not,
    before it is over. *)

include Burrow_core.Backend.S with type collection := collection
(** A document without an [_id] gets a string, whatever the database, that of an upsert too. *)

(** {1 A list that stays right} *)

val subscribe : collection -> Burrow_core.Backend.query -> (Burrow_core.Bson.t list -> unit) -> Burrow_core.Backend.handle
(** Tells what {!find} gives, before it returns and again after each write that changes it: always the whole list, in its order.
    {[
      let newest = Backend.query ~selector:(Bson.doc [ ("room", Bson.str "kitchen") ]) ~sort:(Bson.doc [ ("at", Bson.int (-1)) ]) ~limit:50 () in
      let shown = Burrow_db.subscribe messages newest (fun docs -> show docs) in
      Fun.protect wait ~finally:shown.stop
    ]}
    The query is asked again each time, and once for all that a transaction has changed. So this is for what fits on a page. For more than that there are
    {!observe_changes} and {!observe}, which say what has changed, but not where it is in the order. *)

(** {1 What can go wrong}

    What a database refuses is {!Burrow_core.Query.Refused.Refused} with MongoDB's number, the same everywhere: 11000 for a key that
    is there already, 121 for a document that the validator does not let in, 18 and 13 for who may not enter or do this. A server can
    be away as well. *)

exception Unreachable of { why : string; maybe_done : bool }
(** No server is there, or the connection to it broke. By then it has been looked for, and what can be sent twice has been sent again,
    for the 30 seconds of [serverSelectionTimeoutMS]: a cluster whose primary fails has a new one after about ten. So it is for the
    operator, or to be told to who waits.

    With [maybe_done] it was sent and the answer did not come, so it is done or it is not. An insert with an [_id] made before can
    then simply be repeated: 11000 says that it was done.
    {[
      let order = Bson.doc [ ("_id", Bson.str (Query.Id.random_id ())); ("item", Bson.str "shovel") ] in
      let rec save () =
        match Burrow_db.insert orders order with
        | _ | (exception Query.Refused.Refused (11000, _)) -> ()
        | exception Burrow_db.Unreachable _ -> Eio.Time.sleep clock 1.; save ()
      in
      save ()
    ]} *)

(** {1 Transactions} *)

val transaction : (unit -> 'a) -> 'a
(** What it writes is there when it returns and gone if it raises. It reads its own writes, and nobody else sees them before. A
    transaction in a transaction is part of the outer one.
    {[
      Burrow_db.transaction (fun () ->
          ignore (Burrow_db.update stock item take_one);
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
