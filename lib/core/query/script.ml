open Refused

type condition = { holds : Bson.t -> bool; holds_at : at:int -> size:int -> bool }

type machine = {
  condition : string -> condition;
  func : string -> kept:bool -> Bson.t list -> Bson.t;
  fold : string -> kept:bool -> Bson.t -> Bson.t list -> Bson.t;
  emitting : string -> Bson.t -> Bson.t list;
}

type user = Conditions | Expressions
type t = { mutable machine : (machine * user) option; stored : unit -> Bson.t list; scope : unit -> (string * Bson.t) list option }

let library : (scope:(string * Bson.t) list -> stored:Bson.t list -> machine) option ref = ref None
let make ?(stored = fun () -> []) ?(scope = fun () -> None) () = { machine = None; stored; scope }
let of_ = function Some t -> t | None -> refuse 4660800 "$function cannot be used inside a validator."

let machine t user =
  match (t.machine, !library) with
  | Some (machine, first), _ ->
    if first <> user then refuse 4649200 "A single operation cannot use both JavaScript aggregation expressions and $where.";
    machine
  | None, Some begin_ ->
    let scope = t.scope () in
    let stored = if user = Conditions || scope <> None then t.stored () else [] in
    let machine = begin_ ~scope:(Option.value ~default:[] scope) ~stored in
    t.machine <- Some (machine, user);
    machine
  | None, None -> (
    match user with
    | Conditions -> refuse 6108304 "no globalScriptEngine in $where parsing"
    | Expressions -> refuse 31264 "Cannot run server-side javascript without the javascript engine enabled")

let condition t (v : Bson.t) =
  match v with
  | String "" | Code "" -> refuse 2 "code for $where cannot be empty"
  | String text | Code text -> (machine t Conditions).condition text
  | Code_with_scope _ -> refuse 4649201 "$where no longer supports deprecated BSON type CodeWScope"
  | _ -> refuse 2 "$where got bad type"

let func t text = let f = lazy ((machine t Expressions).func text) in fun ~kept args -> (Lazy.force f) ~kept args
let fold t text = let f = lazy ((machine t Expressions).fold text) in fun ~kept state all -> (Lazy.force f) ~kept state all
let emitting t text = let f = lazy ((machine t Expressions).emitting text) in fun doc -> (Lazy.force f) doc
