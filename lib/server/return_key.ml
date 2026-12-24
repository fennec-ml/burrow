open Burrow
open Query

let refuse () = Ask.refuse_option "returnKey"
let is_in (range : Plan.range) key = String.compare range.lo key <= 0 && Option.fold ~none:true ~some:(fun hi -> String.compare key hi < 0) range.hi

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

let in_index ?collation (scan : _ Plan.scan) (spec : Key.spec) =
  let ranges = List.concat_map Plan.all_ranges scan.runs in
  (* a mongod asks nothing of the later fields where nothing is asked of the first one *)
  let asked = if Plan.is_everything scan then [] else scan.values and entry values = (Key.key spec values, values) in
  let group values = Key.key spec (List.filteri (fun i _ -> i < scan.turns) values) in
  let in_order (a, its) (b, others) =
    let c = if scan.turns = 0 then String.compare a b else match String.compare (group its) (group others) with 0 -> String.compare b a | c -> c in
    if scan.backwards then -c else c
  in
  fun doc ->
    (* a range can end in the [_id] behind the values *)
    let id = Key.key (Key.id_in collation) (Option.to_list (Bson.get doc "_id")) in
    let is_read (key, values) = List.exists (fun range -> is_in range (key ^ id)) ranges && admits spec key values asked in
    match List.sort in_order (List.filter is_read (List.map entry (Key.rows spec doc))) with
    | [] -> None
    | (_, values) :: _ -> Some (Bson.Document (List.map2 (fun (f : Key.field) v -> (f.name, v)) spec.fields values))

let nothing = Bson.Document []

let of_scan ~by_id ?collation (scan : Plan.about Plan.scan) =
  match scan.source with
  | Records when Plan.is_everything scan && not by_id -> fun _ -> Some nothing
  | Records -> in_index scan Key.id
  | Entries { spec = { kind = Ordered | Wildcard; collation = None; _ } as spec; _ } -> in_index ?collation scan spec
  | Entries _ -> refuse ()

let of_plan ~by_id ?collation (plan : Plan.about Plan.t) =
  if Option.is_some plan.nearest then refuse ();
  let scans = if Option.is_some plan.text then [] else List.map (of_scan ~by_id ?collation) plan.scans in
  fun doc -> Option.value ~default:nothing (List.find_map (fun key_of -> key_of doc) scans)
