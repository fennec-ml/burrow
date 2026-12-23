open Refused

let missing = Fold.missing

type filter = { identifier : string; test : Bson.t -> bool; mutable used : bool }

type tree = Leaf of Operator.t | Fields of { named : t; matched : tree option } | Elements of { array : string; picked : (filter * tree) list }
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

let path_of names = String.concat "." (List.rev names)

(* An element can be meant by its number, by $ and by filters at once, so trees can meet while a document is updated. *)
let rec merge path a b =
  let add compare name all (key, tree) = alter compare key (function None -> tree | Some there -> merge (name key :: path) there tree) all in
  match (a, b) with
  | Fields a, Fields b ->
    let matched = match (a.matched, b.matched) with Some x, Some y -> Some (merge ("$" :: path) x y) | None, m | m, None -> m in
    Fields { named = List.fold_left (add compare_names Fun.id) a.named b.named; matched }
  | Elements a, Elements b -> Elements { a with picked = List.fold_left (add compare_filters (fun f -> "$[" ^ f.identifier ^ "]")) a.picked b.picked }
  | _ -> refuse 40 "Update created a conflict at '%s'" (path_of path)

type step = Field of string | Matched | Filtered of string

(* [above] has the names on the way, the last first. *)
let rec plant ~filter ~conflict operator above steps there =
  let conflicts () = raise (conflict (path_of above)) in
  let below name = plant ~filter ~conflict operator (name :: above) in
  let named, matched = match there with Some (Fields f) -> (f.named, f.matched) | _ -> ([], None) in
  let picked = match there with Some (Elements e) -> e.picked | _ -> [] in
  match (steps, there) with
  | [], None -> Leaf operator
  | Field name :: rest, (None | Some (Fields _)) -> Fields { named = alter compare_names name (below name rest) named; matched }
  | Matched :: rest, (None | Some (Fields _)) -> Fields { named; matched = Some (below "$" rest matched) }
  | Filtered id :: rest, (None | Some (Elements _)) ->
    Elements { array = path_of above; picked = alter compare_filters (filter id) (below ("$[" ^ id ^ "]") rest) picked }
  | _ -> conflicts ()

let in_reverse paths =
  let rec compare_paths a b = match (a, b) with x :: a, y :: b -> ( match compare_names y x with 0 -> compare_paths a b | c -> c) | _ -> List.compare_lengths b a in
  List.map (fun ((path, _) as one) -> (String.split_on_char '.' path, one)) paths |> Pace.sort (fun (a, _) (b, _) -> compare_paths a b) |> List.map snd

let add ~filter ~conflict operator name steps t = alter compare_names name (plant ~filter ~conflict operator [ name ] steps) t

let rec apart = function
  | Fields { named; matched = None } ->
    List.concat_map (fun (name, tree) -> List.map (fun tree -> Fields { named = [ (name, tree) ]; matched = None }) (apart tree)) named
  | tree -> [ tree ]

let rec positional t =
  let rec inside = function
    | Leaf _ -> false
    | Fields { named; matched } -> Option.is_some matched || positional named
    | Elements { picked; _ } -> List.exists (fun (_, tree) -> inside tree) picked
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
let numbered (c : Operator.context) named matched =
  match (matched, c.matched) with
  | None, _ -> named
  | Some _, None -> refuse 2 "The positional operator did not find the match needed from the query."
  | Some tree, Some i ->
    let name = string_of_int i in
    alter compare_names name (function None -> tree | Some there -> merge [ name ] there tree) named

(* what is to be done to an element, by all filters that it passes *)
let rec picks place e = function
  | [] -> None
  | (filter, tree) :: more ->
    if filter.test e then match picks place e more with None -> Some tree | Some other -> Some (merge [ place ] tree other) else picks place e more

(* The value a place has afterwards, by == the same if nothing changes. *)
let rec change c place tree (v : Bson.t) : Bson.t =
  match (tree, v) with
  | Leaf operator, _ -> Option.value ~default:v (operator.change c v)
  | Fields { named; matched }, Document fields ->
    let after = apply c (numbered c named matched) fields in
    if after == fields then v else Document after
  | Fields { named; matched }, Array elements ->
    let after = List.fold_left (in_elements c place) elements (numbered c named matched) in
    if after == elements then v else Array after
  | Fields { named; matched }, _ -> List.iter (no_place c place v) (numbered c named matched); v
  | Elements { picked; _ }, Array elements ->
    let changed = ref false in
    let element e =
      match picks place e picked with
      | None -> e
      | Some tree -> ( match change c place tree e with v when v == e -> e | v -> changed := true; if v == missing then Null else v)
    in
    let after = List.map element elements in
    if !changed then Array after else v
  | Elements _, _ -> refuse 2 "Cannot apply array updates to non-array element %s: %s" place (Bson.to_string v)

and apply c t fields =
  let find = Wide.finder ~asked:(List.length t) fields in
  let rec ask changed added = function
    | [] -> with_fields (taker changed) ~to_come:(List.length changed) added fields
    | (name, tree) :: rest -> (
      match find name with
      | Some ((_, old) as field) -> ( match change c name tree old with v when v == old -> ask changed added rest | v -> ask ((field, v) :: changed) added rest)
      | None -> ( match create c tree with v when v == missing -> ask changed added rest | v -> ask changed ((name, v) :: added) rest))
  in
  ask [] [] t

and in_elements c place elements ((name, tree) as child) =
  match Operator.index name with
  | -1 -> no_place c place (Array elements) child; elements
  | i -> (
    match List.nth_opt elements i with
    | Some old -> ( match change c name tree old with v when v == old -> elements | v -> set_element i (if v == missing then Null else v) elements)
    | None -> (
      match create c tree with
      | v when v == missing -> elements
      | v ->
        if i - List.length elements > 1_500_000 then refuse 34 "can't backfill more than 1500000 elements";
        set_element i v elements))

(* Where there is nothing yet. [refused] is called when something would come to a place that cannot be. *)
and create ?refused c tree : Bson.t =
  match tree with
  | Leaf operator ->
    let v = Option.value ~default:missing (operator.change c missing) in
    if v != missing || (match operator.kind with Takes -> true | _ -> false) then Option.iter (fun refused -> refused ()) refused;
    v
  | Fields { named; matched } -> (
    let field (name, tree) = match create ?refused c tree with v when v == missing -> None | v -> Some (name, v) in
    match List.filter_map field (numbered c named matched) with [] -> missing | fields -> Document fields)
  | Elements { array; _ } -> refuse 2 "The path '%s' must exist in the document in order to apply array updates." array

and no_place c place v (name, tree) =
  ignore (create c tree ~refused:(fun () -> refuse 28 "Cannot create field '%s' in element {%s: %s}" name place (Bson.to_string v)))

(* ---- what it did --------------------------------------------------------------------------------------------- *)

(* What did not change is the same by ==. So is a null that was written again. *)
let stayed c tree v w = v == w && match tree with Leaf operator -> operator.change c v = None | _ -> true

(* Below a place whose value is another one now. *)
let rec below c tree (before : Bson.t) (after : Bson.t) : Delta.change =
  match (tree, before, after) with
  | Leaf { kind = Pushes appends; _ }, Array old, Array elements when appends (List.length old) ->
    let n = List.length old in
    Within (Delta.elements (List.filteri (fun i _ -> i >= n) (List.mapi (fun i v -> (i, Delta.New v)) elements)))
  | Fields { named; matched }, Document before, Document after -> Within (delta c (numbered c named matched) ~before ~after)
  | Fields { named; matched }, Array old, Array elements ->
    let element (name, tree) =
      match Operator.index name with
      | -1 -> None
      | i -> Option.map (fun change -> (i, change)) (between c tree (List.nth_opt old i) (List.nth_opt elements i))
    in
    Within (Delta.elements (List.filter_map element (numbered c named matched)))
  | Elements { picked; array }, Array old, Array elements -> (
    (* the only one that a filter picked is told by itself, the only one of several that is another one now as a whole *)
    let element i (v, w) = Option.map (fun tree -> (i, (tree, v, w))) (picks array v picked) in
    let matched = List.filter_map Fun.id (List.mapi element (List.map2 (fun v w -> (v, w)) old elements)) in
    match (matched, List.filter (fun (_, (tree, v, w)) -> not (stayed c tree v w)) matched) with
    | [ (i, (tree, v, w)) ], _ -> Within (Delta.elements [ (i, below c tree v w) ])
    | _, [ (i, (_, _, w)) ] -> Within (Delta.elements [ (i, Is w) ])
    | _ -> Is after)
  | _ -> Is after

and between c tree before after =
  match (before, after) with
  | None, None -> None
  | Some _, None -> Some Delta.Gone
  | None, Some v -> Some (New v)
  | Some v, Some w -> if stayed c tree v w then None else Some (below c tree v w)

and delta c t ~before ~after =
  let asked = List.length t in
  let before = Wide.finder ~asked before and after = Wide.finder ~asked after in
  let field (name, tree) = Option.map (fun change -> (name, change)) (between c tree (Option.map snd (before name)) (Option.map snd (after name))) in
  Delta.fields (List.filter_map field t)
