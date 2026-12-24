open Refused

type condition = { holds : Bson.t -> bool; holds_at : at:int -> size:int -> bool }

type machine = {
  condition : string -> condition;
  func : string -> kept:bool -> Bson.t list -> Bson.t;
  fold : string -> kept:bool -> Bson.t -> Bson.t list -> Bson.t;
  emitting : string -> Bson.t -> Bson.t list;
  rest : unit -> unit;
}

type user = Conditions | Expressions

(* the ones do not see what the others do *)
type shared = { mutable conditions : machine option; expressions : machine option ref }
type t = { shared : shared; mutable user : user option; stored : unit -> Bson.t list; scope : unit -> (string * Bson.t) list option }

let library : (scope:(string * Bson.t) list -> stored:Bson.t list -> machine) option ref = ref None
let share ?beside () = { conditions = None; expressions = (match beside with Some shared -> shared.expressions | None -> ref None) }
let make ?(shared = share ()) ?(stored = fun () -> []) ?(scope = fun () -> None) () = { shared; user = None; stored; scope }
let rest { conditions; expressions } = List.iter (Option.iter (fun machine -> machine.rest ())) [ conditions; !expressions ]
let of_ = function Some t -> t | None -> refuse 4660800 "$function cannot be used inside a validator."

let begin_ t user =
  match (!library, user) with
  | Some begin_, _ ->
    let scope = t.scope () in
    let stored = if user = Conditions || scope <> None then t.stored () else [] in
    begin_ ~scope:(Option.value ~default:[] scope) ~stored
  | None, Conditions -> refuse 6108304 "no globalScriptEngine in $where parsing"
  | None, Expressions -> refuse 31264 "Cannot run server-side javascript without the javascript engine enabled"

let machine t user =
  if t.user <> None && t.user <> Some user then
    refuse 4649200 "A single operation cannot use both JavaScript aggregation expressions and $where.";
  let there = match user with Conditions -> t.shared.conditions | Expressions -> !(t.shared.expressions) in
  let machine = match there with Some machine -> machine | None -> begin_ t user in
  (match user with Conditions -> t.shared.conditions <- Some machine | Expressions -> t.shared.expressions := Some machine);
  t.user <- Some user;
  machine

let condition t (v : Bson.t) =
  match v with
  | String "" | Code "" -> refuse 2 "code for $where cannot be empty"
  | String text | Code text -> (machine t Conditions).condition text
  | Code_with_scope _ -> refuse 4649201 "$where no longer supports deprecated BSON type CodeWScope"
  | _ -> refuse 2 "$where got bad type"

let func t text = let f = lazy ((machine t Expressions).func text) in fun ~kept args -> (Lazy.force f) ~kept args
let fold t text = let f = lazy ((machine t Expressions).fold text) in fun ~kept state all -> (Lazy.force f) ~kept state all
let emitting t text = let f = lazy ((machine t Expressions).emitting text) in fun doc -> (Lazy.force f) doc
