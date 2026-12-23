open Burrow
open Query

type end_ = Bson.t * bool
type interval = { from : end_; upto : end_ }
type t = (string * interval list) list

let none = []

(* ---- the values that a selector names --------------------------------------------------------------------- *)

let rec of_condition : Matcher.condition -> Bson.t list = function
  | Eq (Array (first :: _) as v) -> [ v; first ]
  | Eq v | Lt v | Lte v | Gt v | Gte v -> [ v ]
  | In (values, patterns) -> List.concat_map (fun v -> of_condition (Eq v)) (Array.to_list values) @ List.concat_map (fun p -> of_condition (Regex p)) patterns
  | Regex p ->
    let pattern, options = Pattern.source p in
    let behind prefix = Option.map (fun next -> Bson.String next) (Key_codec.successor prefix) in
    let prefix = match Pattern.prefix p with Some prefix -> Bson.String prefix :: Option.to_list (behind prefix) | None -> [] in
    Regex { pattern; options } :: prefix
  | Not conditions -> List.concat_map of_condition conditions
  | _ -> []

let rec named : Matcher.node -> Bson.t list = function
  | Field (_, condition) -> of_condition condition
  | And nodes | Or nodes | Nor nodes -> List.concat_map named nodes
  | Doc _ -> []

(* ---- where they lie --------------------------------------------------------------------------------------------- *)

module Keys = Map.Make (String)

(* the ends of the ranges as they are found in keys, and the values that these ends stand for *)
type side = { values : Bson.t Keys.t; low : end_ Keys.t; high : end_ Keys.t }

(* where the values of one kind begin and end; the end is that of the next kind, if there is no last one *)
let kind_of (v : Bson.t) : (Bson.t * end_) option =
  let id c = Bson.Object_id (String.make 24 c) in
  match v with
  | Int _ | Int64 _ | Float _ | Decimal128 _ -> Some (Float neg_infinity, (Float infinity, true))
  | String _ | Symbol _ -> Some (String "", (Document [], false))
  | Document _ -> Some (Document [], (Array [], false))
  | Binary _ -> Some (Binary { subtype = 0; data = "" }, (id '0', false))
  | Object_id _ -> Some (id '0', (id 'f', true))
  | Bool _ -> Some (Bool false, (Bool true, true))
  | Date _ -> Some (Date Int64.min_int, (Date Int64.max_int, true))
  | Timestamp _ -> let most = 0xffff_ffff in Some (Timestamp { t = 0; i = 0 }, (Timestamp { t = most; i = most }, true))
  | _ -> None

(* The place before a value, and the one after it, in an ascending field or in one that has them the other way round. *)
let sides values =
  let complement = Key_codec.complement and after s = Option.value ~default:"" (Key_codec.successor s) in
  let turned s = after (complement s) in
  let add key v side = if Keys.mem key side then side else Keys.add key v side in
  (* what a string begins with is no value itself, and reaches from the first that does so to the next that does not *)
  let beginning (up, down) v e =
    let first = e ^ "\000" in
    ( { up with low = add first (v, true) up.low; high = add e (v, false) up.high },
      { down with low = add (turned e) (v, false) down.low; high = add (turned first) (v, true) down.high } )
  in
  let value all v =
    let e = Key_codec.encode v in
    let up, down = match v with Bson.String _ -> beginning all v (String.sub e 0 (String.length e - 2)) | _ -> all in
    ( { values = add e v up.values; low = up.low |> add e (v, true) |> add (after e) (v, false); high = up.high |> add (after e) (v, true) |> add e (v, false) },
      { values = down.values;
        low = down.low |> add (complement e) (v, true) |> add (turned (after e)) (v, true) |> add (turned e) (v, false);
        high = down.high |> add (turned e) (v, true) |> add (turned (after e)) (v, false) } )
  in
  let kind (up, down) v =
    match kind_of v with
    | None -> (up, down)
    | Some (first, last) ->
      let bracket = Key_codec.bracket (Bson.type_rank v) in
      let starts = match first with Float _ -> after Key_codec.nan | _ -> bracket in
      ( { up with low = add starts (first, true) up.low; high = add (after bracket) last up.high },
        { down with low = add (turned (after bracket)) last down.low; high = add (turned starts) (first, true) down.high } )
  in
  let none = { values = Keys.empty; low = Keys.empty; high = Keys.empty } in
  List.fold_left kind (List.fold_left value (none, none) values) values

(* ---- from bytes to values ----------------------------------------------------------------------------------------- *)

let behind n s = String.sub s n (String.length s - n)
let everything down = if down then { from = (Max_key, true); upto = (Min_key, true) } else { from = (Min_key, true); upto = (Max_key, true) }

(* no encoding begins another, so the last one before the key is the one that it begins with, if there is one *)
let first_value ~down (up : side) key =
  let key = if down then Key_codec.complement key else key in
  match Keys.find_last_opt (fun e -> String.compare e key <= 0) up.values with
  | Some (e, v) when String.starts_with ~prefix:e key -> Some ((if down then Key_codec.complement e else e), v)
  | _ -> None

let rec intervals ((up, turned) as sides) (fields : Key.field list) (r : Plan.range) =
  match fields with
  | [] -> []
  | { down; _ } :: others -> (
    let within e = match r.hi with None -> false | Some hi -> String.starts_with ~prefix:e hi || Key_codec.successor e = r.hi in
    match first_value ~down up r.lo with
    | Some (e, v) when within e ->
      let n = String.length e in
      let hi = match r.hi with Some hi when String.starts_with ~prefix:e hi -> Some (behind n hi) | _ -> None in
      { from = (v, true); upto = (v, true) } :: intervals sides others { lo = behind n r.lo; hi }
    | _ ->
      let side = if down then turned else up and all = everything down in
      let from = Option.value ~default:all.from (Keys.find_opt r.lo side.low) in
      let upto = Option.value ~default:all.upto (Option.bind r.hi (fun hi -> Keys.find_opt hi side.high)) in
      { from; upto } :: List.map (fun (f : Key.field) -> everything f.down) others)

let of_scan (spec : Key.spec) selector (scan : _ Plan.scan) =
  let sides = sides (named (Matcher.node selector)) in
  let ranges = List.concat_map (fun (run : Plan.run) -> run.ranges) scan.runs in
  let rows = List.map (intervals sides spec.fields) ranges in
  let distinct l = List.rev (List.fold_left (fun known i -> if List.mem i known then known else i :: known) [] l) in
  let not_empty { from = v, first; upto = w, last } = (first && last) || not (Bson.equal v w) in
  let turn i = if scan.backwards then { from = i.upto; upto = i.from } else i in
  List.mapi (fun i (f : Key.field) -> (f.name, distinct (List.filter not_empty (List.map (fun row -> turn (List.nth row i)) rows)))) spec.fields

let is_everything i = match (i.from, i.upto) with ((Bson.Min_key, _), (Max_key, _)) | ((Max_key, _), (Min_key, _)) -> true | _ -> false
let narrows t field = match List.assoc_opt field t with Some [ i ] -> not (is_everything i) | Some _ -> true | None -> false

let same field a b = List.assoc_opt field a = List.assoc_opt field b

let ends t =
  let of_field (field, intervals) =
    match intervals with [] -> None | first :: _ -> Some (field, first.from, (List.nth intervals (List.length intervals - 1)).upto)
  in
  List.filter_map of_field t

let shown t =
  let text { from = from, first; upto = upto, last } =
    Bson.String (Printf.sprintf "%s%s, %s%s" (if first then "[" else "(") (Shown.value from) (Shown.value upto) (if last then "]" else ")"))
  in
  Bson.Document (List.map (fun (field, l) -> (field, Bson.Array (List.map text l))) t)
