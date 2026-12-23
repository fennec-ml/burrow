type source = Find of Backend.query | Pipeline of Bson.t list

type ops = {
  write : ordered:bool -> Backend.write list -> Backend.written;
  find_and_update :
    sort:Bson.t -> fields:Bson.t -> filters:Bson.t list -> upsert:bool -> after:bool -> Bson.t -> Bson.t -> Bson.t option;
  find_and_remove : sort:Bson.t -> fields:Bson.t -> Bson.t -> Bson.t option;
  all : source -> Bson.t list;
  iter : source -> size:int -> (Bson.t -> unit) -> unit;
  count : Bson.t -> int;
  estimated_count : unit -> int;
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
  watch : (Backend.change -> unit) -> Backend.handle;
  fence : (unit -> unit) -> unit;
  ensure_index :
    ?partial:Bson.t -> ?expire_after:float -> ?options:(string * Bson.t) list -> name:string -> keys:Bson.t -> unique:bool -> sparse:bool -> unit ->
    unit;
  drop_index : name:string -> unit;
  index_names : unit -> string list;
  ensure_validator : Bson.t option -> unit;
}

exception Unreachable of { why : string; maybe_done : bool }

let () =
  Printexc.register_printer (function
    | Unreachable { why; maybe_done } -> Some ("MongoDB server: " ^ why ^ if maybe_done then ", and it is not known whether this was done" else "")
    | _ -> None)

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
