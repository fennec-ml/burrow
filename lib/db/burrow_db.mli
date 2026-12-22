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
(** Creates it if it is new. A transaction cannot, once it has read or written, so open collections before. *)

include Burrow_core.Backend.S with type collection := collection

(** {1 Transactions} *)

val transaction : (unit -> 'a) -> 'a
(** What it writes is there when it returns and gone if it raises. It reads its own writes. A transaction in a transaction is
    part of the outer one. They run one after another, so keep them short.
    {[
      Burrow_db.transaction (fun () ->
          ignore (Burrow_db.update stock ~multi:false ~upsert:false item take_one);
          Burrow_db.insert orders order)
    ]} *)

val on_commit : (unit -> unit) -> unit
(** Runs this after the outermost transaction has committed, never if it rolls back; at once outside a transaction. For what cannot
    be taken back, like sending a mail. If it raises, the others still run. *)

(** For a package that provides [mongodb://]. *)
module Driver = Driver
