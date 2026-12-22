type ops = {
  insert : Bson.t -> unit;
  update : multi:bool -> upsert:bool -> ?filters:Bson.t list -> Bson.t -> Bson.t -> int;
  remove : Bson.t -> int;
  find : Backend.query -> Bson.t list;
  iter : Backend.query -> size:int -> (Bson.t -> unit) -> unit;
  count : Bson.t -> int;
  aggregate : Bson.t list -> Bson.t list;
  distinct : string -> Bson.t -> Bson.t list;
}

type raw = ..
type session = { raw : raw; commit : unit -> unit; abort : unit -> unit }

type collection = {
  direct : ops;
  within : raw -> ops;
  observe_changes :
    Backend.query ->
    added:(string -> Bson.t -> unit) ->
    changed:(string -> Bson.t -> string list -> unit) ->
    removed:(string -> unit) ->
    Backend.handle;
  fence : (unit -> unit) -> unit;
  ensure_index : ?partial:Bson.t -> ?expire_after:float -> name:string -> keys:Bson.t -> unique:bool -> sparse:bool -> unit -> unit;
  drop_index : name:string -> unit;
  index_names : unit -> string list;
  ensure_validator : Bson.t option -> unit;
}

exception Try_again of exn

type database = { collection : string -> collection; begin_ : unit -> session }
type t = sw:Eio.Switch.t -> uri:string -> db:string -> database

let installed : t option Atomic.t = Atomic.make None
let install d = Atomic.set installed (Some d)

let connect ~sw ~uri ~db =
  match Atomic.get installed with
  | Some driver -> driver ~sw ~uri ~db
  | None ->
    failwith
      "a mongodb:// address needs the package burrow-mongoc: add burrow-mongoc to the libraries of your program and call \
       Burrow_mongoc.install () when it starts"
