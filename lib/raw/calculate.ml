open Query

type t = {
  handle : nativeint;
  collation : Collation.t option;
  pace : unit -> unit;
  matches : Raw.t -> bool;
  columns : Calculation.column Lazy.t array;
  mutable odd : int;
  mutable wrong : (exn * Printexc.raw_backtrace) option;
}

(* which only C makes: a value, and a sum *)
type state =
  | Place of { at : int; size : int; kind : int }
  | Total of { floats : Total.floats; ints : int; longs : int; doubles : int; decimals : int; exact : int  (** where their sum is *) }
[@@warning "-unused-constructor"]

type group = { documents : int; by : state list; states : state list }

(* What only OCaml knows, as C takes it at once: a number, a text and the like as they are, and all others as the only field of a document. *)
type told = Nothing | Simple of Bson.t | Written of string

type stage = At_end | More | In_doubt | Odd_values | Unwritten | Too_much_for_one | Wrong [@@warning "-unused-constructor"]

external begin_ : Calculation.t -> Collation.t option -> nativeint = "burrow_calculate_begin"
external close : nativeint -> unit = "burrow_calculate_close" [@@noalloc]
external follow : nativeint -> Scan.t -> int -> bool -> unit = "burrow_calculate_follow" [@@noalloc]
external read : nativeint -> Source.t -> unit = "burrow_calculate_read" [@@noalloc]
external give : nativeint -> int -> bool -> Raw.t list -> unit = "burrow_calculate_give"
external rest : nativeint -> unit = "burrow_calculate_rest"
external was_shared : nativeint -> bool = "burrow_calculate_was_shared" [@@noalloc]
external go_on : nativeint -> Collation.t option -> stage = "burrow_calculate_go_on"
external doubted : nativeint -> Raw.t list = "burrow_calculate_doubted"
external let_in : nativeint -> bool list -> unit = "burrow_calculate_let_in" [@@noalloc]
external odd : nativeint -> Raw.t list * int list list = "burrow_calculate_odd"
external known : nativeint -> told list -> unit = "burrow_calculate_known"
external unwritten : nativeint -> state list = "burrow_calculate_unwritten"
external write : nativeint -> string list -> unit = "burrow_calculate_write"
external comes_later : nativeint -> bool = "burrow_calculate_comes_later" [@@noalloc]
external arrived : nativeint -> int = "burrow_calculate_arrived" [@@noalloc]
external next : nativeint -> group list = "burrow_calculate_next"

let begin_ ?collation ?(pace = Pace.now) ~matches (asked : Calculation.t) =
  let computed = Option.fold ~none:0 ~some:(fun ((f : Formula.t), _) -> Array.length f.results) asked.computed in
  let columns = Array.init (Array.length asked.fields + computed) (fun n -> lazy (Calculation.column asked n)) in
  { handle = begin_ asked collation; collation; pace; matches; columns; odd = 0; wrong = None }

let close t = close t.handle
let arrived t = arrived t.handle
let odd_values = odd
let odd t = t.odd
let was_shared t = was_shared t.handle
let missing = function Place { kind = 0; _ } -> true | _ -> false
let value = function Place { at; size; kind } -> Raw.value ~at ~size ~kind | Total _ -> Null

(* All that they read together, or everything. *)
let read_by columns =
  let add all (c : Calculation.column) = match (all, c.reads) with Some all, Some paths -> Some (List.rev_append paths all) | _ -> None in
  Option.map (List.sort_uniq String.compare) (List.fold_left add (Some []) columns)

let as_told (v : Bson.t) =
  match v with
  | _ when v == Fold.missing -> Nothing
  | Null | Bool _ | Int _ | Int64 _ | Float _ | Date _ -> Simple v
  | String s when String.length s < 1 lsl 20 -> Simple v
  | _ -> Written (Codec.encode (Document [ ("", v) ]))

(* What each of them has in its columns, one behind the other. Mostly they are all asked for the same ones. *)
let of_odd t (raws, columns) =
  let last = ref ([], [], Fun.const Bson.Null) in
  let of_one told raw numbers =
    let known, _, _ = !last in
    if known != numbers then begin
      let columns = List.map (fun n -> Lazy.force t.columns.(n)) numbers in
      last := (numbers, columns, Raw.decode ?only:(read_by columns))
    end;
    let _, columns, decode = !last in
    let doc = decode raw in
    t.odd <- t.odd + List.length columns;
    List.fold_left (fun told (c : Calculation.column) -> as_told (c.value doc) :: told) told columns
  in
  List.rev (List.fold_left2 of_one [] raws columns)

let answer t = function
  | At_end | More | Wrong -> ()
  | In_doubt -> let_in t.handle (List.map t.matches (doubted t.handle))
  | Odd_values -> known t.handle (of_odd t (odd_values t.handle))
  | Unwritten ->
    let all = unwritten t.handle in
    t.odd <- t.odd + List.length all;
    write t.handle (List.map (fun v -> Key_codec.encode (Collation.value t.collation (value v))) all)
  | Too_much_for_one -> Refused.refuse 13548 "a document has more than 125 MB in the fields that it is grouped by"

(* Where several help, the documents that OCaml is asked about do not come in their order. The first mistake is that which one alone would have come to. *)
let rec go t =
  t.pace ();
  match (go_on t.handle t.collation, t.wrong) with
  | At_end, _ -> ()
  | Wrong, Some (e, trace) -> Printexc.raise_with_backtrace e trace
  | next, _ ->
    (try answer t next with e when comes_later t.handle -> t.wrong <- Some (e, Printexc.get_raw_backtrace ()));
    go t

let follow ?helpers t scan =
  follow t.handle scan (match helpers with Some n -> n | None -> Helpers.most ()) (Option.is_some helpers);
  Fun.protect ~finally:(fun () -> rest t.handle) (fun () -> go t)

let read t source = read t.handle source; go t
let give ?(times = 1) ?(passing = false) t raws = give t.handle times passing raws; go t

(* ---- what comes of it ----------------------------------------------------------------------------------- *)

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
