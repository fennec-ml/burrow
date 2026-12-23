open Refused

let missing = Fold.missing

type filter = { identifier : string; test : Bson.t -> bool; mutable used : bool }

type tree = Leaf of Operator.t | Fields of { named : t; matched : tree option } | Elements of (filter * tree) list
and t = (string * tree) list

(* ---- several paths ------------------------------------------------------------------------------ *)

(* The fields of a document are taken in this order, and new ones appear in it: numbers by their size, others by their bytes. *)
let compare_names a b =
  let number s = s <> "" && s.[0] >= '1' && s.[0] <= '9' in
  let longer = String.length a - String.length b in
  if longer <> 0 && number a && number b then longer else String.compare a b

let compare_filters a b = String.compare a.identifier b.identifier

(* what is under a key becomes what [f] makes of it *)
let[@tail_mod_cons] rec alter compare key f = function
  | [] -> [ (key, f None) ]
  | ((k, v) as e) :: rest as l -> (
    match compare key k with
    | 0 -> (k, f (Some v)) :: rest
    | c when c < 0 -> (key, f None) :: l
    | _ -> e :: alter compare key f rest)

(* An element can be meant by its number, by $ and by filters at once, so trees can meet while a document is updated. *)
let rec merge (place : Operator.place) a b =
  let add compare name all (key, tree) = alter compare key (function None -> tree | Some there -> merge (Under (place, name key)) there tree) all in
  match (a, b) with
  | Fields a, Fields b ->
    let matched = match (a.matched, b.matched) with Some x, Some y -> Some (merge (Under (place, "$")) x y) | None, m | m, None -> m in
    Fields { named = List.fold_left (add compare_names Fun.id) a.named b.named; matched }
  | Elements a, Elements b -> Elements (List.fold_left (add compare_filters (fun f -> "$[" ^ f.identifier ^ "]")) a b)
  | _ -> refuse 40 "Update created a conflict at '%s'" (Operator.path place)

type step = Field of string | Matched | Filtered of string

let rec plant ~filter ~conflict operator (place : Operator.place) steps there =
  let conflicts () = raise (conflict (Operator.path place)) in
  let below name = plant ~filter ~conflict operator (Under (place, name)) in
  let named, matched = match there with Some (Fields f) -> (f.named, f.matched) | _ -> ([], None) in
  let picked = match there with Some (Elements picked) -> picked | _ -> [] in
  match (steps, there) with
  | [], None -> Leaf operator
  | Field name :: rest, (None | Some (Fields _)) -> Fields { named = alter compare_names name (below name rest) named; matched }
  | Matched :: rest, (None | Some (Fields _)) -> Fields { named; matched = Some (below "$" rest matched) }
  | Filtered id :: rest, (None | Some (Elements _)) -> Elements (alter compare_filters (filter id) (below ("$[" ^ id ^ "]") rest) picked)
  | _ -> conflicts ()

let in_reverse paths =
  let rec compare_paths a b = match (a, b) with x :: a, y :: b -> ( match compare_names y x with 0 -> compare_paths a b | c -> c) | _ -> List.compare_lengths b a in
  List.map (fun ((path, _) as one) -> (String.split_on_char '.' path, one)) paths |> Pace.sort (fun (a, _) (b, _) -> compare_paths a b) |> List.map snd

let add ~filter ~conflict operator name steps t = alter compare_names name (plant ~filter ~conflict operator (Under (Top, name)) steps) t

let rec apart = function
  | Fields { named; matched = None } ->
    List.concat_map (fun (name, tree) -> List.map (fun tree -> Fields { named = [ (name, tree) ]; matched = None }) (apart tree)) named
  | tree -> [ tree ]

let rec positional t =
  let rec inside = function
    | Leaf _ -> false
    | Fields { named; matched } -> Option.is_some matched || positional named
    | Elements picked -> List.exists (fun (_, tree) -> inside tree) picked
  in
  List.exists (fun (_, tree) -> inside tree) t

(* ---- changing a value ------------------------------------------------------------------------------ *)

(* What a field has changed to, asked for each once. Only the first of two that are named alike is one that changes. *)
let taker changed =
  if Wide.few changed then fun field -> List.assq_opt field changed
  else begin
    let table = Hashtbl.create 256 in
    List.iter (fun ((name, _), v) -> Hashtbl.replace table name v) changed;
    fun (name, _) -> let v = Hashtbl.find_opt table name in Hashtbl.remove table name; v
  end

(* The fields, of which some have [changed] to another value or to none, and behind them those that were [added], last to first.
   So many of the changed ones are [to_come]. *)
let[@tail_mod_cons] rec with_fields changed ~to_come added fields =
  match (to_come, added, fields) with
  | 0, [], _ -> fields
  | _, _, [] -> List.rev added
  | _, _, ((name, _) as field) :: rest -> (
    match if to_come = 0 then None else changed field with
    | None -> field :: with_fields changed ~to_come added rest
    | Some v ->
      let to_come = to_come - 1 in
      if v == missing then with_fields changed ~to_come added rest else (name, v) :: with_fields changed ~to_come added rest)

let[@tail_mod_cons] rec set_element i v = function
  | _ :: rest when i = 0 -> v :: rest
  | e :: rest -> e :: set_element (i - 1) v rest
  | [] when i = 0 -> [ v ]
  | [] -> Bson.Null :: set_element (i - 1) v []

(* with what is at $ under its number *)
let numbered (c : Operator.context) place named matched =
  match (matched, c.matched) with
  | None, _ -> named
  | Some _, None -> refuse 2 "The positional operator did not find the match needed from the query."
  | Some tree, Some i -> alter compare_names (string_of_int i) (function None -> tree | Some there -> merge (Nth (place, i)) there tree) named

let nothing = Fields { named = []; matched = None }

(* what is to be done to an element, by all filters that it passes *)
let rec picked above i e tree = function
  | [] -> tree
  | (filter, more) :: rest ->
    picked above i e (if not (filter.test e) then tree else if tree == nothing then more else merge (Nth (above, i)) tree more) rest

(* The value a place has afterwards, by == the same if nothing changes. *)
let rec change c place tree (v : Bson.t) : Bson.t =
  match (tree, v) with
  | Leaf operator, _ -> Option.value ~default:v (operator.change c place v)
  | Fields { named; matched }, Document fields ->
    let after = in_fields c place fields (numbered c place named matched) in
    if after == fields then v else Document after
  | Fields { named; matched }, Array elements ->
    let after = List.fold_left (in_elements c place) elements (numbered c place named matched) in
    if after == elements then v else Array after
  | Fields { named; matched }, _ -> List.iter (no_place c place v) (numbered c place named matched); v
  | Elements filters, Array elements ->
    let changed = ref false in
    let element i e =
      let tree = picked place i e nothing filters in
      if tree == nothing then e
      else match change c (Nth (place, i)) tree e with v when v == e -> e | v -> changed := true; if v == missing then Null else v
    in
    let after = List.mapi element elements in
    if !changed then Array after else v
  | Elements _, _ -> refuse 2 "Cannot apply array updates to non-array element %s: %s" (Operator.name place) (Bson.to_string v)

and in_fields c above fields t = ask c above (Wide.finder ~asked:(List.length t) fields) fields [] [] t

(* What is done so far: fields that have [changed] to another value, and those that were [added], the last first. *)
and ask c above find fields changed added = function
  | [] -> with_fields (taker changed) ~to_come:(List.length changed) added fields
  | (name, tree) :: rest -> (
    let place = Operator.Under (above, name) in
    match find name with
    | Some ((_, old) as field) -> (
      match change c place tree old with
      | v when v == old -> ask c above find fields changed added rest
      | v -> ask c above find fields ((field, v) :: changed) added rest)
    | None -> (
      match create c place tree with
      | v when v == missing -> ask c above find fields changed added rest
      | v -> ask c above find fields changed ((name, v) :: added) rest))

and in_elements c place elements ((name, tree) as child) =
  match Operator.index name with
  | -1 -> no_place c place (Array elements) child; elements
  | i -> (
    let place = Operator.Under (place, name) in
    match List.nth_opt elements i with
    | Some old -> ( match change c place tree old with v when v == old -> elements | v -> set_element i (if v == missing then Null else v) elements)
    | None -> (
      match create c place tree with
      | v when v == missing -> elements
      | v ->
        if i - List.length elements > 1_500_000 then refuse 34 "can't backfill more than 1500000 elements";
        set_element i v elements))

(* Where there is nothing yet. [refused] is called when something would come to a place that cannot be. *)
and create ?refused c place tree : Bson.t =
  match tree with
  | Leaf operator ->
    let v = Option.value ~default:missing (operator.change c place missing) in
    let takes = match operator.kind with Takes -> true | _ -> false in
    if v != missing || takes then Option.iter (fun refused -> refused ~takes place) refused;
    v
  | Fields { named; matched } -> (
    let field (name, tree) = match create ?refused c (Under (place, name)) tree with v when v == missing -> None | v -> Some (name, v) in
    match List.filter_map field (numbered c place named matched) with [] -> missing | fields -> Document fields)
  | Elements _ -> refuse 2 "The path '%s' must exist in the document in order to apply array updates." (Operator.path place)

and no_place c place v (name, tree) =
  let refused ~takes wanted =
    let element = Printf.sprintf "{%s: %s}" (Operator.name place) (Bson.to_string v) in
    if takes then refuse 28 "Cannot use the part (%s) of (%s) to traverse the element (%s)" name (Operator.path wanted) element
    else refuse 28 "Cannot create field '%s' in element %s" name element
  in
  ignore (create c (Under (place, name)) tree ~refused)

let apply c t fields = in_fields c Top fields t

(* ---- what it did --------------------------------------------------------------------------------------------- *)

let within make = function [] -> None | changes -> Some (Delta.Within (make changes))

(* What did not change is the same by ==, and is told of only where an operator gave back the very same: a null was written again. *)
let rec told c tree (before : Bson.t) (after : Bson.t) : Delta.change option =
  match (tree, before, after) with
  | Leaf operator, _, _ when before == after && operator.change c Top before = None -> None
  | Leaf { kind = Pushes appends; _ }, Array old, Array elements when appends (List.length old) ->
    let n = List.length old in
    within Delta.elements (List.filteri (fun i _ -> i >= n) (List.mapi (fun i v -> (i, Delta.New v)) elements))
  | Leaf _, _, _ -> Some (Is after)
  | Fields { named; matched }, Document before, Document after -> within Delta.fields (told_fields c (numbered c Top named matched) before after)
  | Fields { named; matched }, Array old, Array elements ->
    let element (name, tree) =
      match Operator.index name with
      | -1 -> None
      | i -> Option.map (fun change -> (i, change)) (between c tree (List.nth_opt old i) (List.nth_opt elements i))
    in
    within Delta.elements (List.filter_map element (numbered c Top named matched))
  | Elements filters, Array old, Array elements -> (
    (* the only one that a filter picked is told by itself, the only one of several that is another one now as a whole *)
    let element i (v, w) = match picked Top i v nothing filters with tree when tree == nothing -> None | tree -> Some (i, w, told c tree v w) in
    let matched = List.filter_map Fun.id (List.mapi element (List.map2 (fun v w -> (v, w)) old elements)) in
    match (matched, List.filter (fun (_, _, change) -> Option.is_some change) matched) with
    | _, [] -> None
    | [ (i, _, Some change) ], _ -> Some (Within (Delta.elements [ (i, change) ]))
    | _, [ (i, w, _) ] -> Some (Within (Delta.elements [ (i, Is w) ]))
    | _ -> Some (Is after))
  | _ -> if before == after then None else Some (Is after)

and between c tree before after =
  match (before, after) with
  | Some v, Some w -> told c tree v w
  | Some _, None -> Some Gone
  | None, Some v -> Some (New v)
  | None, None -> None

and told_fields c t before after =
  let asked = List.length t in
  let before = Wide.finder ~asked before and after = Wide.finder ~asked after in
  let field (name, tree) = Option.map (fun change -> (name, change)) (between c tree (Option.map snd (before name)) (Option.map snd (after name))) in
  List.filter_map field t

let delta c t ~before ~after = Delta.fields (told_fields c t before after)
