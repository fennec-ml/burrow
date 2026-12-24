(** A MongoDB server of our own on this computer, for development and tests. It runs as a replica set of one, so that transactions
    and live queries work, and only programs on this computer reach it. It ends when this program does, however that ends.

    This is a whole test. In its [dune] file it has [(libraries burrow.core burrow.db burrow-mongoc eio_main)].

    {[
      open Burrow_core

      let () =
        Burrow_mongoc.Mongod.with_ @@ fun server ->
        Eio_main.run @@ fun _ ->
        Eio.Switch.run @@ fun sw ->
        let db = Burrow_db.connect ~sw (Burrow_mongoc.Mongod.uri server ~db:"shop") in
        let orders = Burrow_db.collection db "orders" in
        ignore (Burrow_db.insert orders (Bson.doc [ ("paid", Bson.bool false) ]));
        assert (Burrow_db.count orders (Bson.doc [ ("paid", Bson.bool false) ]) = 1)
    ]}

    These functions block, and need no scheduler. Who starts a server need not call {!Burrow_mongoc.install}. *)

type t

val find : unit -> string option
(** The [mongod] that is installed: on the [PATH], or where the usual installers put it. *)

val start : ?dir:string -> ?port:int -> ?arguments:string list -> unit -> t
(** Returns when it can be written to, which takes about a second. Without [dir] its data is temporary, and gone when it stops.
    Without [port] it gets a free one. [arguments] are more for its command line, such as [["--setParameter"; "enableTestCommands=1"]].
    Raises [Failure] if there is no [mongod], or it does not start, and then with the end of its log. *)

val uri : ?db:string -> t -> string
val stop : t -> unit

val with_ : (t -> 'a) -> 'a
(** A temporary one for as long as the function runs. *)
