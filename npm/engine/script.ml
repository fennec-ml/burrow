open Refused

(* There are no functions here: a page has an engine for them, but often it may not run what is only a text. *)

type condition = { holds : Bson.t -> bool; holds_at : at:int -> size:int -> bool }

type machine = {
  condition : string -> condition;
  func : string -> kept:bool -> Bson.t list -> Bson.t;
  fold : string -> kept:bool -> Bson.t -> Bson.t list -> Bson.t;
  emitting : string -> Bson.t -> Bson.t list;
  rest : unit -> unit;
}

type shared = unit
type t = unit

let library = ref None
let none _ = refuse 31264 "Cannot run server-side javascript without the javascript engine enabled"
let share ?beside:_ () = ()
let rest () = ()
let make ?shared:_ ?stored:_ ?scope:_ () = ()
let of_ _ = ()
let condition _ _ = refuse 6108304 "no globalScriptEngine in $where parsing"
let func _ _ ~kept:_ = none
let fold _ _ ~kept:_ _ = none
let emitting _ _ = none
