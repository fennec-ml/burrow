(** What a package provides so that [mongodb://] addresses work. [burrow-mongoc] does; a program that never connects to a MongoDB
    server need not build it. *)

type ops = {
  insert : Bson.t -> unit;  (** it has its [_id] *)
  update : multi:bool -> upsert:bool -> Bson.t -> Bson.t -> int;
  remove : Bson.t -> int;
  find : Backend.query -> Bson.t list;
  find_one : Backend.query -> Bson.t option;
  count : Bson.t -> int;
  aggregate : Bson.t list -> Bson.t list;
  distinct : string -> Bson.t -> Bson.t list;
}

type raw = ..
(** A driver's own session, which it alone looks into. *)

(** An open transaction. *)
type session = { raw : raw; commit : unit -> unit; abort : unit -> unit }

type collection = {
  direct : ops;
  within : raw -> ops;  (** the same operations as part of that transaction *)
  observe_changes :
    Backend.query ->
    added:(string -> Bson.t -> unit) ->
    changed:(string -> Bson.t -> string list -> unit) ->
    removed:(string -> unit) ->
    Backend.handle;
  fence : (unit -> unit) -> unit;
  ensure_index : name:string -> keys:Bson.t -> unique:bool -> sparse:bool -> unit;
  drop_index : name:string -> unit;
  index_names : unit -> string list;
  ensure_validator : Bson.t option -> unit;
}

type database = { collection : string -> collection; begin_ : unit -> session }
type t = sw:Eio.Switch.t -> uri:string -> db:string -> database

val install : t -> unit

val connect : t
(** Through the installed driver.
    @raise Failure if there is none *)
