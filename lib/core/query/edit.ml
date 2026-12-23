open Refused

let missing = Fold.missing

(* The fields of a document are taken in this order, and new ones appear in it: numbers by their size, others by their bytes. *)
module Names = Map.Make (struct
  type t = string

  let compare a b =
    let number s = s <> "" && s.[0] >= '1' && s.[0] <= '9' in
    let longer = String.length a - String.length b in
    if longer <> 0 && number a && number b then longer else String.compare a b
end)

type filter = { identifier : string; test : Bson.t -> bool; mutable used : bool }
type tree = Leaf of Operator.t | Fields of { named : t; matched : tree option } | Elements of (filter * tree) Names.t
and t = tree Names.t

(* ---- several paths ------------------------------------------------------------------------------ *)

(* An element can be meant by its number, by $ and by filters at once, so trees can meet while a document is updated. *)
let rec merge (place : Operator.place) a b =
  match (a, b) with
  | Fields a, Fields b ->
    let matched = match (a.matched, b.matched) with Some x, Some y -> Some (merge (Under (place, "$")) x y) | None, m | m, None -> m in
    Fields { named = Names.union (fun name a b -> Some (merge (Under (place, name)) a b)) a.named b.named; matched }
  | Elements a, Elements b -> Elements (Names.union (fun id (filter, a) (_, b) -> Some (filter, merge (Under (place, "$[" ^ id ^ "]")) a b)) a b)
  | _ -> refuse 40 "Update created a conflict at '%s'" (Operator.path place)

type step = Field of string | Matched | Filtered of string

let rec plant ~filter ~conflict operator (place : Operator.place) steps there =
  let conflicts () = raise (conflict (Operator.path place)) in
  let below name rest there = plant ~filter ~conflict operator (Under (place, name)) rest there in
  let named, matched = match there with Some (Fields f) -> (f.named, f.matched) | _ -> (Names.empty, None) in
  let picked = match there with Some (Elements picked) -> picked | _ -> Names.empty in
  match (steps, there) with
  | [], None -> Leaf operator
  | Field name :: rest, (None | Some (Fields _)) -> Fields { named = Names.update name (fun there -> Some (below name rest there)) named; matched }
  | Matched :: rest, (None | Some (Fields _)) -> Fields { named; matched = Some (below "$" rest matched) }
  | Filtered id :: rest, (None | Some (Elements _)) ->
    let filter = filter id in
    Elements (Names.update id (fun there -> Some (filter, below ("$[" ^ id ^ "]") rest (Option.map snd there))) picked)
  | _ -> conflicts ()

let add ~filter ~conflict operator name steps t =
  Names.update name (fun there -> Some (plant ~filter ~conflict operator (Under (Top, name)) steps there)) t

let rec apart = function
  | Fields { named; matched = None } ->
    let alone (name, tree) = List.map (fun tree -> Fields { named = Names.singleton name tree; matched = None }) (apart tree) in
    List.concat_map alone (Names.bindings named)
  | tree -> [ tree ]

let rec positional t =
  let rec inside = function
    | Leaf _ -> false
    | Fields { named; matched } -> Option.is_some matched || positional named
    | Elements picked -> Names.exists (fun _ (_, tree) -> inside tree) picked
  in
  Names.exists (fun _ tree -> inside tree) t

(* ---- changing a value ------------------------------------------------------------------------------ *)

(* The fields from the [i]th on, of which some have [changed], by their numbers, to another value or to none. Behind them come those
   that were [added], last to first. *)
let[@tail_mod_cons] rec with_fields i changed added fields =
  match (changed, fields) with
  | [], _ when List.is_empty added -> fields
  | _, [] -> List.rev added
  | (at, v) :: changed, (name, _) :: rest when at = i ->
    if v == missing then with_fields (i + 1) changed added rest else (name, v) :: with_fields (i + 1) changed added rest
  | _, field :: rest -> field :: with_fields (i + 1) changed added rest

(* by the numbers of the fields; a few are put in one by one, for that takes less than to begin sorting *)
let rec insert ((i, _) as change) = function ((j, _) as first) :: rest when j < i -> first :: insert change rest | rest -> change :: rest

let in_order = function
  | ([] | [ _ ]) as changed -> changed
  | changed when Wide.few changed -> List.fold_left (fun sorted change -> insert change sorted) [] changed
  | changed -> Pace.sort (fun (i, _) (j, _) -> Int.compare i j) changed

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
  | Some tree, Some i -> Names.update (string_of_int i) (function None -> matched | Some there -> Some (merge (Nth (place, i)) there tree)) named

let nothing = Fields { named = Names.empty; matched = None }

(* what is to be done to an element, by all filters that it passes *)
let rec picked above i e tree = function
  | [] -> tree
  | (_, (filter, more)) :: rest ->
    picked above i e (if not (filter.test e) then tree else if tree == nothing then more else merge (Nth (above, i)) tree more) rest

(* The value a place has afterwards, by == the same if nothing changes. *)
let rec change c place tree (v : Bson.t) : Bson.t =
  Pace.step ();
  match (tree, v) with
  | Leaf operator, _ -> Option.value ~default:v (operator.change c place v)
  | Fields { named; matched }, Document fields ->
    let after = in_fields c place fields (numbered c place named matched) in
    if after == fields then v else Document after
  | Fields { named; matched }, Array elements ->
    let after = Names.fold (in_elements c place) (numbered c place named matched) elements in
    if after == elements then v else Array after
  | Fields { named; matched }, _ -> Names.iter (no_place c place v) (numbered c place named matched); v
  | Elements filters, Array elements ->
    let filters = Names.bindings filters and changed = ref false in
    let element i e =
      let tree = picked place i e nothing filters in
      if tree == nothing then e
      else match change c (Nth (place, i)) tree e with v when v == e -> e | v -> changed := true; if v == missing then Null else v
    in
    let after = List.mapi element elements in
    if !changed then Array after else v
  | Elements _, _ -> refuse 2 "Cannot apply array updates to non-array element %s: %s" (Operator.name place) (Bson.to_string v)

and in_fields c above fields t =
  let there = Wide.of_fields fields in
  (* fields that have changed, by their numbers, and those that are new, the last first *)
  let one name tree ((changed, added) as so_far) =
    let place = Operator.Under (above, name) in
    match Wide.find there name with
    | At (i, old) -> ( match change c place tree old with v when v == old -> so_far | v -> ((i, v) :: changed, added))
    | Nowhere -> ( match create c place tree with v when v == missing -> so_far | v -> (changed, (name, v) :: added))
  in
  let changed, added = Names.fold one t ([], []) in
  with_fields 0 (in_order changed) added fields

and in_elements c place name tree elements =
  match Operator.index name with
  | -1 -> no_place c place (Array elements) name tree; elements
  | i -> (
    Pace.after i;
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
    match List.filter_map field (Names.bindings (numbered c place named matched)) with [] -> missing | fields -> Document fields)
  | Elements _ -> refuse 2 "The path '%s' must exist in the document in order to apply array updates." (Operator.path place)

and no_place c place v name tree =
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
  | Fields { named; matched }, Array before, Array after ->
    let before = Array.of_list before and after = Array.of_list after in
    let value l i = if i < Array.length l then Some l.(i) else None in
    let element (name, tree) =
      match Operator.index name with
      | -1 -> None
      | i -> Option.map (fun change -> (i, change)) (between c tree (value before i) (value after i))
    in
    within Delta.elements (List.filter_map element (Names.bindings (numbered c Top named matched)))
  | Elements filters, Array old, Array elements -> (
    (* the only one that a filter picked is told by itself, the only one of several that is another one now as a whole *)
    let filters = Names.bindings filters in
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
  let before = Wide.of_fields before and after = Wide.of_fields after in
  let value there name = match Wide.find there name with At (_, v) -> Some v | Nowhere -> None in
  let field (name, tree) = Option.map (fun change -> (name, change)) (between c tree (value before name) (value after name)) in
  List.filter_map field (Names.bindings t)

let delta c t ~before ~after = Delta.fields (told_fields c t before after)
