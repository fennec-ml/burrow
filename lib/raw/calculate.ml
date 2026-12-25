open Query

type t = {
  handle : nativeint;
  collation : Collation.t option;
  pace : unit -> unit;
  matches : Raw.t -> bool;
  key : Raw.t -> string;
  columns : Calculation.column Lazy.t array;
  gathers : bool; (* arrays, *)
  mutable has : int; (* and so many values at most are in those that others have gathered *)
  mutable odd : int;
  mutable wrong : (exn * Printexc.raw_backtrace) option;
}

(* which only C makes *)
type place = { at : int; size : int; kind : int; sorted : bool }

(* What only OCaml knows, as C takes it at once: a number, a text and the like as they are, and all others as the only field of a document. *)
type told = Nothing | No_element | Simple of Bson.t | Written of string

type stage = At_end | More | In_doubt | Odd_values | Unwritten | Unsorted | Too_much_for_one | Too_much_in_one | Wrong [@@warning "-unused-constructor"]

external begin_ : Calculation.t -> Collation.t option -> nativeint = "burrow_calculate_begin"
external close : nativeint -> unit = "burrow_calculate_close" [@@noalloc]
external follow : nativeint -> Scan.t -> begun:bool -> int -> bool -> unit = "burrow_calculate_follow" [@@noalloc]
external read : nativeint -> Source.t -> unit = "burrow_calculate_read" [@@noalloc]
external columns : nativeint -> Burrow_lmdb.txn -> Burrow_lmdb.dbi -> Burrow_lmdb.dbi -> int array -> unit = "burrow_calculate_columns"
external looked_up : nativeint -> int = "burrow_calculate_looked_up" [@@noalloc]
external give : nativeint -> int -> bool -> Raw.t list -> unit = "burrow_calculate_give"
external take : nativeint -> nativeint -> unit = "burrow_calculate_take"
external sift : nativeint -> Raw.t list -> unit = "burrow_calculate_sift"
external sifted : nativeint -> string = "burrow_calculate_sifted"
external rest : nativeint -> unit = "burrow_calculate_rest"
external was_shared : nativeint -> bool = "burrow_calculate_was_shared" [@@noalloc]
external go_on : nativeint -> Collation.t option -> stage = "burrow_calculate_go_on"
external doubted : nativeint -> Raw.t list = "burrow_calculate_doubted"
external let_in : nativeint -> bool list -> unit = "burrow_calculate_let_in" [@@noalloc]
external odd : nativeint -> Raw.t list * int list list = "burrow_calculate_odd"
external known : nativeint -> told list -> unit = "burrow_calculate_known"
external unwritten : nativeint -> place list = "burrow_calculate_unwritten"
external write : nativeint -> string list -> unit = "burrow_calculate_write"
external unsorted : nativeint -> Raw.t list = "burrow_calculate_unsorted"
external sort : nativeint -> string list -> unit = "burrow_calculate_sort"
external ends_before : nativeint -> int -> bool = "burrow_calculate_ends_before" [@@noalloc]
external arrived : nativeint -> int -> int = "burrow_calculate_arrived" [@@noalloc]
external count : nativeint -> int = "burrow_calculate_count" [@@noalloc]
external documents_of : nativeint -> only_keys:bool -> int -> Raw.t list = "burrow_calculate_documents"

let begin_ ?collation ?(pace = Pace.now) ~matches (asked : Calculation.t) =
  let computed = Option.fold ~none:0 ~some:(fun ((f : Formula.t), _) -> Array.length f.results) asked.computed in
  let columns = Array.init (Array.length asked.fields + computed) (fun n -> lazy (Calculation.column asked n)) in
  let key =
    match asked.result with
    | Rows { order; _ } -> let decode = Raw.decode ~only:(List.map fst (Sorter.fields order)) in fun raw -> Sort_key.of_document order (decode raw)
    | Groups _ | Number -> Fun.const ""
  in
  let gathers = match asked.result with Groups { outputs; _ } -> Array.exists (function _, Calculation.(Elements _ | Ranked _) -> true | _ -> false) outputs | _ -> false in
  { handle = begin_ asked collation; collation; pace; matches; key; columns; gathers; has = 0; odd = 0; wrong = None }

let close t = close t.handle
let arrived ?(through = 0) t = arrived t.handle through
let odd_values = odd
let odd t = t.odd
let was_shared t = was_shared t.handle

(* All that they read together, or everything. *)
let read_by columns =
  let add all (c : Calculation.column) = match (all, c.reads) with Some all, Some paths -> Some (List.rev_append paths all) | _ -> None in
  Option.map (List.sort_uniq String.compare) (List.fold_left add (Some []) columns)

let as_told (v : Bson.t) =
  match v with
  | _ when v == Fold.missing -> Nothing
  | _ when v == Path.empty -> No_element
  | Null | Bool _ | Int _ | Int64 _ | Float _ | Date _ -> Simple v
  | String s when String.length s < 1 lsl 20 -> Simple v
  | _ -> Written (Codec.encode (Document [ ("", v) ]))

(* What [f] adds for one document after the other. Where it raises, what comes before that document is still to be done, and can have a mistake as well: so it is
   kept until C says that it counts. *)
let of_each t f documents =
  let rec go number told = function
    | [] -> told
    | one :: others -> (
      match f told one with
      | told -> go (number + 1) told others
      | exception e when ends_before t.handle number -> t.wrong <- Some (e, Printexc.get_raw_backtrace ()); told)
  in
  List.rev (go 0 [] documents)

(* What each of them has in its columns, one behind the other. Mostly they are all asked for the same ones. *)
let of_odd t (raws, columns) =
  let last = ref ([], [], Fun.const Bson.Null) in
  let of_one told (raw, numbers) =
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
  of_each t of_one (List.combine raws columns)

let answer t = function
  | At_end | More | Wrong -> ()
  | In_doubt -> let_in t.handle (of_each t (fun counts raw -> t.matches raw :: counts) (doubted t.handle))
  | Odd_values -> known t.handle (of_odd t (odd_values t.handle))
  | Unwritten ->
    let all = unwritten t.handle in
    t.odd <- t.odd + List.length all;
    let seen { at; size; kind; sorted } = (if sorted then Collation.sorted else Collation.value) t.collation (Raw.value ~at ~size ~kind) in
    write t.handle (List.map (fun place -> Key_codec.encode (seen place)) all)
  | Unsorted ->
    let all = unsorted t.handle in
    t.odd <- t.odd + List.length all;
    sort t.handle (List.map t.key all)
  | Too_much_for_one -> Refused.refuse 13548 "a document has more than 125 MB in the fields that it is grouped by"
  | Too_much_in_one -> Fold.too_large ()

(* Whoever keeps an eye on it does so once more when it holds all that it will. *)
let rec go t =
  t.pace ();
  match (go_on t.handle t.collation, t.wrong) with
  | At_end, _ -> t.pace ()
  | Wrong, Some (e, trace) -> Printexc.raise_with_backtrace e trace
  | next, _ -> answer t next; go t

let follow ?helpers ?(begun = false) t scan =
  follow t.handle scan ~begun (match helpers with Some n -> n | None -> Helpers.most ()) (Option.is_some helpers);
  Fun.protect ~finally:(fun () -> rest t.handle) (fun () -> go t)

let read t source = read t.handle source; go t
let columns t txn ~index ~documents numbers = columns t.handle txn index documents numbers; go t; looked_up t.handle
let give ?(times = 1) ?(passing = false) t raws = give t.handle times passing raws; go t

let gathered t = if t.gathers then arrived t else t.has

let take t before =
  t.has <- gathered before;
  take t.handle before.handle;
  go t

let sift t raws =
  match List.filter (fun (raw : Raw.t) -> not raw.sure) raws with
  | [] -> raws
  | asked ->
    sift t.handle asked;
    go t;
    let counts = sifted t.handle and n = ref 0 in
    List.filter (fun (raw : Raw.t) -> raw.sure || (incr n; counts.[!n - 1] = '\001')) raws

(* ---- what comes of it ----------------------------------------------------------------------------------- *)

let count t = count t.handle
let are_few t most = count t <= most && gathered t / 10 <= most
let rec documents ?(only_keys = ref false) ?(at_once = 256) t () =
  match documents_of t.handle ~only_keys:!only_keys at_once with
  | [] -> Seq.Nil
  | raws -> Seq.Cons (raws, documents ~only_keys ~at_once:(Int.min 256 (2 * at_once)) t)
