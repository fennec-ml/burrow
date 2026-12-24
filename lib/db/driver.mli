(** What a package provides so that [mongodb://] addresses work. [burrow-mongoc] does; a program that never connects to a MongoDB
    server need not build it.

    {[
      let install () =
        Burrow_db.Driver.install (fun ~sw ~uri ~db ->
            let client = connect ~sw uri in
            { collection = collection client ~db; begin_ = (fun () -> begin_ client) })
    ]} *)

type source = Find of Backend.query | Pipeline of { stages : Bson.t list; collation : Bson.t option }

(** What {!Burrow_core.Backend.S} says of them holds here too. *)
type ops = {
  write : ordered:bool -> ?collation:Bson.t -> Backend.write list -> Backend.written;
      (** what is inserted has its [_id]. It returns what was refused and does not raise it *)
  find_and_update :
    sort:Bson.t -> fields:Bson.t -> filters:Bson.t list -> upsert:bool -> after:bool -> ?collation:Bson.t -> Bson.t -> Bson.t -> Bson.t option;
  find_and_remove : sort:Bson.t -> fields:Bson.t -> ?collation:Bson.t -> Bson.t -> Bson.t option;
  all : source -> Bson.t list;
  iter : source -> size:int -> (Bson.t -> unit) -> unit;
  count : ?collation:Bson.t -> Bson.t -> int;
  estimated_count : unit -> int;
  distinct : ?collation:Bson.t -> string -> Bson.t -> Bson.t list;
}

type raw = ..
(** A driver's own session, which it alone looks into. *)

(** An open transaction. *)
type session = { raw : raw; commit : unit -> unit; abort : unit -> unit }

type collection = {
  direct : ops;
  within : raw -> ops;  (** the same operations as part of that transaction *)
  observe : ?settled:(unit -> unit) -> Backend.query -> (Observer.move -> unit) -> unit -> unit;
      (** Tells what the query finds before it returns, and from then on what changes, until the result is called. After what was found, and after all that
          is told at a time, it calls [settled]. *)
  latest : Backend.query -> Bson.t list;
      (** What the query finds, with all that [observe] has told, whichever server is asked. *)
  watch : (Backend.change -> unit) -> unit -> unit;
  fence : (unit -> unit) -> unit;
  ensure_index :
    ?partial:Bson.t -> ?expire_after:float -> ?options:(string * Bson.t) list -> ?collation:Bson.t -> name:string -> keys:Bson.t -> unique:bool ->
    sparse:bool -> unit -> unit;
  drop_index : name:string -> unit;
  index_names : unit -> string list;
  ensure_collation : Bson.t -> unit;
  ensure_validator : Bson.t option -> unit;
}

exception Unreachable of { why : string; maybe_done : bool }
(** See {!Burrow_db.Unreachable}. *)

exception Try_again of exn
(** From an operation in a transaction, or its commit: the server gave up on the transaction because another one was in the way,
    and it can work the next time. Then {!Burrow_db.transaction} does all of it again. *)

type database = { collection : string -> collection; begin_ : unit -> session }
type t = sw:Eio.Switch.t -> uri:string -> db:string -> database

val misfit : Bson.t -> string
(** What the [errInfo] of a server says of a document that a validator does not take, as it stands behind the message. *)

val install : t -> unit

val connect : t
(** Through the installed driver. Raises [Failure] if there is none. *)
