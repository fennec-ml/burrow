open Burrow
open Query

type end_ = Bson.t * bool
type interval = { from : end_; upto : end_ }

(* [id]: of the [_id] behind the values, if it is no field of the index *)
type t = { fields : (string * interval list) list; id : (string * interval list) list; collated : bool }

let none = { fields = []; id = []; collated = false }

(* ---- the values that a selector names --------------------------------------------------------------------- *)

(* one of each kind, for where all of them are read *)
let rank = Bson.type_rank
let numbers = Bson.Int 0
let bytes = Bson.Binary { subtype = 0; data = "" }

let of_type : int -> Bson.t = function
  | 1 | 16 | 18 | 19 -> numbers
  | 2 | 14 -> String ""
  | 3 -> Document []
  | 5 -> bytes
  | 7 -> Object_id (String.make 24 '0')
  | 8 -> Bool false
  | 9 -> Date 0L
  | 11 -> Regex { pattern = ""; options = "" }
  | 13 -> Code ""
  | 17 -> Timestamp { t = 0; i = 0 }
  | -1 -> Min_key
  | 127 -> Max_key
  | _ -> Null

let rec of_condition : Selector.condition -> Bson.t list = function
  | Eq (Array []) -> [ Array []; Path.empty ]
  | Eq (Array (first :: _) as v) -> [ v; first ]
  | Eq v | Lt v | Lte v | Gt v | Gte v | Beyond { bound = v; _ } -> [ v ]
  | Type codes -> List.map of_type codes
  | Mod _ -> [ numbers ]
  | Bits _ -> [ numbers; bytes ]
  | Exists -> [ Null ]
  | In (values, patterns) -> List.concat_map (fun v -> of_condition (Eq v)) (Array.to_list values) @ List.concat_map (fun p -> of_condition (Regex p)) patterns
  | Regex p ->
    let pattern, options = Pattern.source p in
    let behind prefix = Option.map (fun next -> Bson.String next) (Key_codec.successor prefix) in
    let prefix = match Pattern.prefix p with Some (prefix, _) -> Bson.String prefix :: Option.to_list (behind prefix) | None -> [ String "" ] in
    Regex { pattern; options } :: prefix
  | Not conditions | Element { inner = Itself conditions; _ } -> List.concat_map of_condition conditions
  | Element { inner = Within test; _ } -> of_test test
  | Collated { keys; _ } -> of_condition keys
  | Size _ | Place _ | Near _ | Never -> []

and of_test : Selector.test -> Bson.t list = function
  | At { condition; _ } | Value { condition; _ } -> of_condition condition
  | All tests | Any tests | Not_all tests | None_of tests -> List.concat_map of_test tests
  | Whole _ | Asks _ | Runs _ -> []

let rec named : Selector.node -> Bson.t list = function
  | Field (_, condition) -> of_condition condition
  | And nodes | Or nodes | Nor nodes -> List.concat_map named nodes
  | Doc { known = Some node; _ } -> named node
  | Text _ | Doc _ -> []

(* ---- where they lie --------------------------------------------------------------------------------------------- *)

module Keys = Map.Make (String)

(* What begins at a place in the keys, and what ends there: a value, and whether it belongs to that. In a field that goes down the two
   change places. *)
type side = { begins : end_ Keys.t; ends : end_ Keys.t }
type places = { values : Bson.t Keys.t; up : side; down : side }

(* the values of one kind: the first, and where they end *)
let kind_of (v : Bson.t) : (Bson.t * end_) option =
  let id c = Bson.Object_id (String.make 24 c) in
  match v with
  | Int _ | Int64 _ | Float _ | Decimal128 _ -> Some (Float neg_infinity, (Float infinity, true))
  | String _ | Symbol _ -> Some (String "", (Document [], false))
  | Document _ -> Some (Document [], (Array [], false))
  | Binary _ -> Some (bytes, (id '0', false))
  | Object_id _ -> Some (id '0', (id 'f', true))
  | Bool _ -> Some (Bool false, (Bool true, true))
  | Date _ -> Some (Date Int64.min_int, (Date Int64.max_int, true))
  | Timestamp _ -> let most = 0xffff_ffff in Some (Timestamp { t = 0; i = 0 }, (Timestamp { t = most; i = most }, true))
  | Regex _ -> Some (Regex { pattern = ""; options = "" }, (Code "", false))
  | Code _ -> Some (Code "", (Code_with_scope ("", []), false))
  | _ -> None

let placed ~told values =
  let complement = Key_codec.complement and after s = Option.value ~default:"" (Key_codec.successor s) in
  let once place end_ map = if Keys.mem place map then map else Keys.add place end_ map in
  let begins place end_ all =
    { all with up = { all.up with begins = once place end_ all.up.begins }; down = { all.down with ends = once (after (complement place)) end_ all.down.ends } }
  in
  let ends place end_ all =
    { all with up = { all.up with ends = once place end_ all.up.ends }; down = { all.down with begins = once (after (complement place)) end_ all.down.begins } }
  in
  let value all v =
    let e = Key_codec.encode v and v = told v in
    let all = { all with values = Keys.add e v all.values; down = { all.down with begins = once (complement e) (v, true) all.down.begins } } in
    let all = all |> begins e (v, true) |> ends e (v, false) |> begins (after e) (v, false) |> ends (after e) (v, true) in
    (* the strings that begin with one end where the next begins that does not *)
    match v with Bson.String s -> let e = Key_codec.beginning s in all |> begins e (v, true) |> ends e (v, false) | _ -> all
  in
  let kinds = List.filter_map (fun v -> Option.map (fun (first, last) -> (Key_codec.bracket (rank v), first, last)) (kind_of v)) values in
  let is_number v = rank v = rank numbers in
  let kind all ((bracket, behind), first, last) =
    let all = ends behind last all in
    if is_number first then all |> begins bracket (Bson.Float nan, true) |> begins (after Key_codec.nan) (first, true) else begins bracket (first, true) all
  in
  (* and what is beside them *)
  let others all ((bracket, behind), first, (last, included)) =
    all |> begins behind (last, not included) |> ends (if is_number first then after Key_codec.nan else bracket) (first, false)
  in
  let nothing = { begins = Keys.empty; ends = Keys.empty } in
  let all = List.fold_left value { values = Keys.empty; up = nothing; down = nothing } values in
  List.fold_left others (List.fold_left kind all kinds) kinds

(* ---- from bytes to values ----------------------------------------------------------------------------------------- *)

let behind n s = String.sub s n (String.length s - n)
let everything down = if down then { from = (Max_key, true); upto = (Min_key, true) } else { from = (Min_key, true); upto = (Max_key, true) }

(* no encoding begins another, so the last one before the key is the one that it begins with, if there is one *)
let first_value ~down places key =
  let key = if down then Key_codec.complement key else key in
  match Keys.find_last_opt (fun e -> String.compare e key <= 0) places.values with
  | Some (e, v) when String.starts_with ~prefix:e key -> Some ((if down then Key_codec.complement e else e), v)
  | _ -> None

let interval places ~down (r : Plan.range) =
  let side = if down then places.down else places.up and all = everything down in
  (* it can begin and end among the entries of one value *)
  let at ends key = match Keys.find_opt key ends with None -> Option.map (fun (_, v) -> (v, true)) (first_value ~down places key) | found -> found in
  { from = Option.value ~default:all.from (at side.begins r.lo); upto = Option.value ~default:all.upto (Option.bind r.hi (at side.ends)) }

(* the cells of a place, by their numbers: they are eight bytes, of which a range can leave out the last ones *)
let cells (r : Plan.range) =
  let number key = Int64.to_int (String.get_int64_be (key ^ String.make Cell.size '\000') 0) in
  let last hi = if String.length hi > Cell.size then number hi else number hi - 1 in
  match r.hi with Some hi when r.lo <> "" -> { from = (Int (number r.lo), true); upto = (Int (last hi), true) } | _ -> everything false

let rec intervals places (fields : Key.field list) (r : Plan.range) =
  match fields with
  | [] -> []
  | { is_place = true; _ } :: others -> cells r :: List.map (fun (f : Key.field) -> everything f.down) others
  | { down; _ } :: others -> (
    let within e = match r.hi with None -> false | Some hi -> String.starts_with ~prefix:e hi || Key_codec.successor e = r.hi in
    match first_value ~down places r.lo with
    | Some (e, v) when within e ->
      let n = String.length e in
      let hi = match r.hi with Some hi when String.starts_with ~prefix:e hi -> Some (behind n hi) | _ -> None in
      { from = (v, true); upto = (v, true) } :: intervals places others { lo = behind n r.lo; hi }
    | _ -> interval places ~down r :: List.map (fun (f : Key.field) -> everything f.down) others)

(* in an index on [$**] the paths are values: one, and all that go on behind its dot, which end where the next sign would come *)
let paths (spec : Key.spec) =
  match Key.part spec with
  | Some { view = Below _; at; _ } -> List.concat_map (fun path -> List.map Bson.str [ path; path ^ "."; path ^ "/" ]) at
  | Some { at; _ } -> List.map Bson.str at
  | None -> []

let places ?(told = Fun.id) spec selector = placed ~told (paths spec @ named (Matcher.node selector))

let of_scan places (spec : Key.spec) (scan : _ Plan.scan) =
  let id = List.filter (fun (id : Key.field) -> not (List.exists (fun (f : Key.field) -> f.name = id.name) spec.fields)) Key.id.fields in
  let rows = List.map (intervals places (spec.fields @ id)) (List.concat_map Plan.all_ranges scan.runs) in
  let distinct l =
    let key { from = v, first; upto = w, last } = (Key_codec.encode v, first, Key_codec.encode w, last) and known = Hashtbl.create 16 in
    List.filter (fun i -> let key = key i in if Hashtbl.mem known key then false else (Hashtbl.add known key (); true)) l
  in
  let not_empty { from = v, first; upto = w, last } = (first && last) || not (Bson.equal v w) in
  let turn i = if scan.backwards then { from = i.upto; upto = i.from } else i in
  let read i (f : Key.field) =
    match List.nth_opt scan.values i with
    | Some { within = _ :: _ as within; _ } -> (if scan.backwards then List.rev else Fun.id) (List.map (interval places ~down:f.down) within)
    | _ -> List.map (fun row -> List.nth row i) rows
  in
  let of_fields first = List.mapi (fun i (f : Key.field) -> (f.name, distinct (List.filter not_empty (List.map turn (read (first + i) f))))) in
  { fields = of_fields 0 spec.fields; id = of_fields (List.length spec.fields) id; collated = Option.is_some spec.collation }

(* the keys may have more than the fields, which are those of texts *)
let whole (spec : Key.spec) =
  let is_down v = Option.fold ~none:false ~some:(fun n -> n < 0.) (Bson.as_float v) in
  { none with fields = List.map (fun (name, v) -> (name, [ everything (is_down v) ])) (Bson.fields spec.keys) }

let is_everything i = match (i.from, i.upto) with ((Bson.Min_key, _), (Max_key, _)) | ((Max_key, _), (Min_key, _)) -> true | _ -> false
let of_field t field = List.assoc_opt field (t.fields @ t.id)
let narrows t field = match of_field t field with Some [ i ] -> not (is_everything i) | Some _ -> true | None -> false
let hides t field = List.mem_assoc field t.id
let same field a b = of_field a field = of_field b field

let is_plain t =
  let has_several (_, intervals) = List.compare_length_with intervals 1 > 0 in
  List.for_all (fun (_, intervals) -> List.for_all is_everything intervals) t.id && List.compare_length_with (List.filter has_several t.fields) 1 <= 0

let ends t =
  let of_field (field, intervals) =
    match intervals with [] -> None | first :: _ -> Some (field, first.from, (List.nth intervals (List.length intervals - 1)).upto)
  in
  List.filter_map of_field t.fields

let shown t =
  let value : Bson.t -> string = function
    | v when v == Path.empty -> "undefined"
    | String key when t.collated -> Message.sort_key key
    | v -> Message.value v
  in
  let text { from = from, first; upto = upto, last } =
    Bson.String (Printf.sprintf "%s%s, %s%s" (if first then "[" else "(") (value from) (value upto) (if last then "]" else ")"))
  in
  Bson.Document (List.map (fun (field, l) -> (field, Bson.Array (List.map text l))) t.fields)
