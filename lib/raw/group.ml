open Query

type by = Fields of Grouping.t | Values of Path.t
type t = { handle : nativeint; by : by; collation : Collation.t option }

(* which only C makes *)
type state =
  | Place of { at : int; size : int; kind : int }
  | Total of { floats : Total.floats; ints : int; longs : int; doubles : int }
[@@warning "-unused-constructor"]

external create : 'a list -> Grouping.fold list -> passing:bool -> nativeint = "burrow_group_create"
external close : nativeint -> unit = "burrow_group_close" [@@noalloc]
external add : nativeint -> Path.t list -> Grouping.fold list -> Collation.t option -> Raw.t list -> Raw.t list option = "burrow_group_add"
external add_values : nativeint -> Path.t -> Collation.t option -> Raw.t list -> Raw.t list option = "burrow_group_add_values"
external ended : nativeint -> bool = "burrow_group_ended" [@@noalloc]
external next : nativeint -> (state list * state list) list = "burrow_group_next"

let create ?collation ?(passing = false) by =
  { by; collation; handle = (match by with Fields g -> create g.by g.folds ~passing | Values path -> create [ path ] [] ~passing) }

let close t = close t.handle

let add ?(times = 1) t raws =
  let folds = function Grouping.Count k when times <> 1 -> Grouping.Count (times * k) | fold -> fold in
  let some =
    match t.by with
    | Fields g -> let folds = if times = 1 then g.folds else List.map folds g.folds in add t.handle g.by folds t.collation
    | Values path -> add_values t.handle path t.collation
  in
  let rec go raws = match some raws with None -> false | Some [] -> true | Some rest -> Pace.now (); go rest in
  go raws

let missing = function Place { kind = 0; _ } -> true | _ -> false

let value (fold : Grouping.fold option) = function
  | Place { at; size; kind } -> Raw.value ~at ~size ~kind
  | Total { floats; ints; longs; doubles } -> (
    let total = Total.given floats ~ints ~longs ~doubles in
    match fold with Some (Average _) -> Total.average total | _ -> Total.sum total)

let made t (values, states) =
  match t.by with
  | Values _ -> value None (List.hd values)
  | Fields g ->
    let by = List.map (fun v -> if missing v then None else Some (value None v)) values in
    Grouping.document g ~by (List.map2 (fun fold s -> value (Some fold) s) g.folds states)

let rec result t () = if ended t.handle then Seq.Nil else Seq.append (List.to_seq (List.map (made t) (next t.handle))) (result t) ()
