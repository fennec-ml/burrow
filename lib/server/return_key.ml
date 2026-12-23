open Burrow
open Query

let refuse () = Ask.refuse_option "returnKey"
let is_in (range : Plan.range) key = String.compare range.lo key <= 0 && Option.fold ~none:true ~some:(fun hi -> String.compare key hi < 0) range.hi

(* Whether a mongod reads this index from its end, for that order. *)
let is_turned ~sort (spec : Key.spec) =
  let by (name, v) =
    let field = List.find_opt (fun (f : Key.field) -> f.name = name) spec.fields in
    Option.map (fun (f : Key.field) -> f.down <> (Bson.as_float v = Some (-1.))) field
  in
  Option.value ~default:false (List.find_map by (Bson.fields sort))

(* Whether each value in this key is what the scan asks of it. *)
let admits spec key values (asked : Plan.value list) =
  let rec go from before values (asked : Plan.value list) =
    match (values, asked) with
    | v :: values, { within; _ } :: asked ->
      let before = before @ [ v ] in
      let upto = String.length (Key.key spec before) in
      (within = [] || List.exists (fun range -> is_in range (String.sub key from (upto - from))) within) && go upto before values asked
    | _ -> true
  in
  go 0 [] values asked

let in_index ~sort (scan : _ Plan.scan) (spec : Key.spec) =
  let ranges = List.concat_map Plan.all_ranges scan.runs and paths = List.map (fun (f : Key.field) -> f.path) spec.fields in
  (* a mongod asks nothing of the later fields where nothing is asked of the first one *)
  let asked = if Plan.is_everything scan then [] else scan.values and entry values = (Key.key spec values, values) in
  let is_read (key, values) = List.exists (fun range -> is_in range key) ranges && admits spec key values asked in
  let is_turned = is_turned ~sort spec in
  let compare (a, _) (b, _) = if is_turned then String.compare b a else String.compare a b in
  fun doc ->
    match List.sort compare (List.filter is_read (List.map entry (Path.tuples ~parallel:171 paths doc))) with
    | [] -> None
    | (_, values) :: _ -> Some (Bson.Document (List.map2 (fun (f : Key.field) v -> (f.name, v)) spec.fields values))

let nothing = Bson.Document []

let of_scan ~by_id ~sort (scan : Plan.about Plan.scan) =
  match scan.source with
  | Records when Plan.is_everything scan && not by_id -> fun _ -> Some nothing
  | Records -> in_index ~sort scan Key.id
  | Entries { spec = { kind = Ordered; collation = None; _ } as spec; _ } -> in_index ~sort scan spec
  | Entries _ -> refuse ()

let of_plan ~by_id ~sort (plan : Plan.about Plan.t) =
  if Option.is_some plan.nearest then refuse ();
  let scans = if Option.is_some plan.text then [] else List.map (of_scan ~by_id ~sort) plan.scans in
  fun doc -> Option.value ~default:nothing (List.find_map (fun key_of -> key_of doc) scans)
