open Query

type by = Fields of Grouping.t | Values of Path.t
type t = { handle : nativeint; by : by }

(* which only C makes *)
type state =
  | Place of { at : int; size : int; kind : int }
  | Total of { floats : Total.floats; ints : int; longs : int; doubles : int }
[@@warning "-unused-constructor"]

external create : 'a list -> Grouping.fold list -> nativeint = "burrow_group_create"
external close : nativeint -> unit = "burrow_group_close" [@@noalloc]
external add : nativeint -> Path.t list -> Grouping.fold list -> Raw.t list -> bool = "burrow_group_add"
external add_values : nativeint -> Path.t -> Raw.t list -> bool = "burrow_group_add_values"
external ended : nativeint -> bool = "burrow_group_ended" [@@noalloc]
external next : nativeint -> state list list = "burrow_group_next"

let create by = { by; handle = (match by with Fields g -> create g.by g.folds | Values path -> create [ path ] []) }
let close t = close t.handle
let add t raws = match t.by with Fields g -> add t.handle g.by g.folds raws | Values path -> add_values t.handle path raws

let missing = function Place { kind = 0; _ } -> true | _ -> false

let value (fold : Grouping.fold option) = function
  | Place { at; size; kind } -> Raw.value ~at ~size ~kind
  | Total { floats; ints; longs; doubles } -> (
    let total = Total.given floats ~ints ~longs ~doubles in
    match fold with Some (Average _) -> Total.average total | _ -> Total.sum total)

let made t states =
  match t.by with
  | Values _ -> value None (List.hd states)
  | Fields g ->
    let values = List.length g.by in
    let by = List.filteri (fun i _ -> i < values) states and folded = List.filteri (fun i _ -> i >= values) states in
    let by = List.map (fun v -> if missing v then None else Some (value None v)) by in
    Grouping.document g ~by (List.map2 (fun fold s -> value (Some fold) s) g.folds folded)

let rec result t () = if ended t.handle then Seq.Nil else Seq.append (List.to_seq (List.map (made t) (next t.handle))) (result t) ()
