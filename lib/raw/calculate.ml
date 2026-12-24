open Query

type t = { handle : nativeint; collation : Collation.t option; pace : unit -> unit; matches : Raw.t -> bool }

(* which only C makes: a value, and a sum *)
type state =
  | Place of { at : int; size : int; kind : int }
  | Total of { floats : Total.floats; ints : int; longs : int; doubles : int; decimals : int; exact : int  (** where their sum is *) }
[@@warning "-unused-constructor"]

type group = { documents : int; by : state list; states : state list }
type stage = At_end | More | In_doubt | Given_up [@@warning "-unused-constructor"]

external begin_ : Calculation.t -> Collation.t option -> nativeint = "burrow_calculate_begin"
external close : nativeint -> unit = "burrow_calculate_close" [@@noalloc]
external follow : nativeint -> Scan.t -> unit = "burrow_calculate_follow" [@@noalloc]
external read : nativeint -> Source.t -> unit = "burrow_calculate_read" [@@noalloc]
external give : nativeint -> int -> bool -> Raw.t list -> unit = "burrow_calculate_give"
external go_on : nativeint -> Collation.t option -> stage = "burrow_calculate_go_on"
external doubted : nativeint -> Raw.t list = "burrow_calculate_doubted"
external let_in : nativeint -> int -> unit = "burrow_calculate_let_in" [@@noalloc]
external arrived : nativeint -> int = "burrow_calculate_arrived" [@@noalloc]
external next : nativeint -> group list = "burrow_calculate_next"

let begin_ ?collation ?(pace = Pace.now) ~matches asked = { handle = begin_ asked collation; collation; pace; matches }
let close t = close t.handle
let arrived t = arrived t.handle

let rec go t =
  t.pace ();
  match go_on t.handle t.collation with
  | At_end -> true
  | Given_up -> false
  | More -> go t
  | In_doubt ->
    List.iteri (fun n raw -> if t.matches raw then let_in t.handle n) (doubted t.handle);
    go t

let follow t scan = follow t.handle scan; go t
let read t source = read t.handle source; go t
let give ?(times = 1) ?(passing = false) t raws = give t.handle times passing raws; go t

(* ---- what comes of it ----------------------------------------------------------------------------------- *)

let missing = function Place { kind = 0; _ } -> true | _ -> false
let value = function Place { at; size; kind } -> Raw.value ~at ~size ~kind | Total _ -> Null
let decimal at = Bson.decimal (Raw.value ~at ~size:16 ~kind:0x13)

let total = function
  | Total { floats; ints; longs; doubles; decimals; exact } ->
    Total.given floats ~ints ~longs ~doubles ~decimals ~exact:(if decimals = 0 then Decimal.zero else decimal exact)
  | Place _ -> Total.make ()

let rec all t () = match next t.handle with [] -> Seq.Nil | groups -> Seq.append (List.to_seq groups) (all t) ()

let groups t grouping outputs =
  let of_group { documents; by; states } =
    let by = List.map (fun v -> if missing v then None else Some (value v)) by and states = Array.of_list states in
    let result = Calculation.result ~documents ~total:(fun n -> total states.(n)) ~value:(fun n -> value states.(n)) in
    Grouping.document grouping ~by (List.map result outputs)
  in
  Seq.map of_group (all t)

let values t = Seq.map (fun group -> value (List.hd group.by)) (all t)
