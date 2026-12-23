open Refused

let missing = Fold.missing

type context = { doc : Bson.t; position : int option; insert : bool }

(* from the value at the path, or [missing], to the new one *)
type leaf = context -> Bson.t -> Bson.t
type step = Name of string * int | Matched | Every | Filtered of string
type tree = Leaf of leaf | Node of (step * tree) list

type t =
  | Operators of { tree : (step * tree) list; filters : (string * (Bson.t -> bool)) list; positional : bool }
  | Replace of (string * Bson.t) list
  | Pipeline of (Bson.t -> Bson.t)

(* ---- the operators ------------------------------------------------------------- *)

let kind v = if v == missing then "missing" else Schema.type_name v

let array name ?(code = 2) f : leaf =
 fun _ v ->
  match v with
  | Array l -> f l
  | v when v == missing -> v
  | v -> refuse code "Cannot apply %s to a value of non-array type %s" name (kind v)

let numeric name combine absent (by : Bson.t) : leaf =
  if not (Num.is_number by) then refuse 14 "Cannot %s with non-numeric argument: %s" name (Bson.to_string by);
  fun _ v ->
    if v == missing then absent
    else if not (Num.is_number v) then refuse 14 "Cannot apply %s to a value of non-numeric type %s" name (kind v)
    else match combine v by with Some v -> v | None -> refuse 2 "Failed to apply %s: integer overflow" name

let keep_if better (v : Bson.t) : leaf = fun _ old -> if old == missing || better (Bson.compare v old) then v else old

let each name (v : Bson.t) =
  match v with
  | Document (("$each", l) :: _ as options) | Document (_ :: ("$each", l) :: _ as options) -> (
    match l with Array l -> (l, options) | v -> refuse 2 "The argument to $each in %s must be an array but it was of type: %s" name (kind v))
  | Document ((k, _) :: _) when Bson.is_operator_key k && k <> "$ref" -> refuse 2 "%s needs $each" name
  | v -> ([ v ], [])

let rec take n = function x :: l when n > 0 -> x :: take (n - 1) l | _ -> []
let rec drop n = function _ :: l when n > 0 -> drop (n - 1) l | l -> l

let push (v : Bson.t) : leaf =
  let values, options = each "$push" v in
  List.iter (fun (k, _) -> if not (List.mem k [ "$each"; "$position"; "$sort"; "$slice" ]) then refuse 2 "Unrecognized clause in $push: %s" k) options;
  let whole key =
    Option.map
      (fun v -> match Num.to_int64 v with Some n -> Int64.to_int n | None -> refuse 2 "The value for %s must be an integer value" key)
      (List.assoc_opt key options)
  in
  let position = whole "$position" and slice = whole "$slice" in
  let sort =
    match List.assoc_opt "$sort" options with
    | None -> Fun.id
    | Some (Document _ as spec) -> Sorter.sort (Sorter.compile spec)
    | Some v -> (
      match Bson.as_float v with
      | Some 1. -> List.stable_sort Bson.compare
      | Some -1. -> List.stable_sort (fun a b -> Bson.compare b a)
      | _ -> refuse 2 "The $sort element value must be either 1 or -1")
  in
  let f l =
    let l =
      match position with
      | None -> l @ values
      | Some p ->
        let p = if p < 0 then max 0 (List.length l + p) else p in
        take p l @ values @ drop p l
    in
    let l = sort l in
    Bson.Array (match slice with None -> l | Some n when n >= 0 -> take n l | Some n -> drop (max 0 (List.length l + n)) l)
  in
  let leaf = array "$push" f in
  fun c v -> if v == missing then f [] else leaf c v

let add_to_set (v : Bson.t) : leaf =
  let values, _ = each "$addToSet" v in
  let f l =
    let fresh = List.fold_left (fun fresh v -> if List.exists (Bson.equal v) l || List.exists (Bson.equal v) fresh then fresh else v :: fresh) [] values in
    if fresh = [] then None else Some (Bson.Array (l @ List.rev fresh))
  in
  let leaf c v = array "$addToSet" (fun l -> Option.value ~default:v (f l)) c v in
  fun c v -> if v == missing then Option.value ~default:(Bson.Array []) (f []) else leaf c v

(* the array without the elements that pass *)
let without name test : leaf =
 fun c v -> array name (fun l -> if List.exists test l then Array (List.filter (fun e -> not (test e)) l) else v) c v

let pull (v : Bson.t) =
  match v with
  | Document ((k, _) :: _) when not (Bson.is_operator_key k) ->
    let selector = Matcher.compile v in
    without "$pull" (function Bson.Document _ as d -> Matcher.matches selector d | _ -> false)
  | v ->
    let conditions = Matcher.condition v in
    without "$pull" (Matcher.holds conditions)

let bit (v : Bson.t) : leaf =
  let ops =
    match v with
    | Document (_ :: _ as d) ->
      List.map
        (fun (op, (by : Bson.t)) ->
          let f = match op with "and" -> Int64.logand | "or" -> Int64.logor | "xor" -> Int64.logxor | _ -> refuse 2 "The $bit modifier only supports 'and', 'or', and 'xor', not '%s'" op in
          match by with Int _ | Int64 _ -> (f, by) | _ -> refuse 2 "The $bit modifier field must be an Integer(32/64 bit)")
        d
    | _ -> refuse 2 "The $bit modifier is not compatible with a %s" (kind v)
  in
  let apply v (f, by) : Bson.t =
    let long = function Bson.Int n -> Int64.of_int n | Int64 n -> n | v -> refuse 2 "Cannot apply $bit to a value of non-integral type %s" (kind v) in
    let r = f (long v) (long by) in
    match (v, by) with Bson.Int _, Bson.Int _ -> Int (Int64.to_int r) | _ -> Int64 r
  in
  fun _ v -> List.fold_left apply (if v == missing then Bson.Int 0 else v) ops

let current_date now (v : Bson.t) : leaf =
  match v with
  | Bool _ | Document [ ("$type", String "date") ] -> fun _ _ -> Date (now ())
  | Document [ ("$type", String "timestamp") ] -> fun _ _ -> Timestamp { t = Int64.to_int (Int64.div (now ()) 1000L); i = 1 }
  | _ -> refuse 2 "$currentDate takes true or {$type: 'date'|'timestamp'}"

let operator ~now name (v : Bson.t) : leaf =
  match name with
  | "$set" -> fun _ _ -> v
  | "$setOnInsert" -> fun c old -> if c.insert then v else old
  | "$unset" -> fun _ _ -> missing
  | "$inc" -> numeric name Num.add v v
  | "$mul" -> numeric name Num.mul (match Num.mul v (Int 0) with Some z -> z | None -> Int 0) v
  | "$min" -> keep_if (fun c -> c < 0) v
  | "$max" -> keep_if (fun c -> c > 0) v
  | "$push" -> push v
  | "$addToSet" -> add_to_set v
  | "$pull" -> pull v
  | "$pullAll" -> (
    match v with
    | Array l -> without name (fun e -> List.exists (Bson.equal e) l)
    | v -> refuse 2 "$pullAll requires an array argument but was given a %s" (kind v))
  | "$pop" -> (
    match Bson.as_float v with
    | Some (1. | -1. as end_) ->
      fun c v ->
        array name ~code:14 (function [] -> v | l -> Array (if end_ < 0. then List.tl l else take (List.length l - 1) l)) c v
    | _ -> refuse 9 "$pop expects 1 or -1, found: %s" (Bson.to_string v))
  | "$bit" -> bit v
  | "$currentDate" -> current_date now v
  | _ -> refuse 9 "Unknown modifier: %s. Expected a valid update modifier or pipeline-style update specified as an array" name

(* ---- the tree -------------------------------------------------------------------- *)

let step path name =
  let n = String.length name in
  if n = 0 then refuse 56 "The update path '%s' contains an empty field name, which is not allowed." path
  else if name = "$" then Matched
  else if name = "$[]" then Every
  else if n > 3 && String.starts_with ~prefix:"$[" name && name.[n - 1] = ']' then Filtered (String.sub name 2 (n - 3))
  else if name.[0] = '$' && not (List.mem name [ "$ref"; "$id"; "$db" ]) then
    refuse 52 "The dollar ($) prefixed field '%s' in '%s' is not allowed in the context of an update's replacement document." name path
  else Name (name, (Path.parse name).index)

(* new fields appear in this order *)
let compare_steps a b =
  match (a, b) with
  | Name (_, i), Name (_, j) when i >= 0 && j >= 0 -> Int.compare i j
  | Name (a, _), Name (b, _) -> String.compare a b
  | _ -> compare a b

let rec insert path steps leaf nodes =
  let conflict () = refuse 40 "Updating the path '%s' would create a conflict at '%s'" path path in
  match steps with
  | [] -> conflict ()
  | s :: rest ->
    let rec go = function
      | (t, node) :: more when compare_steps s t = 0 -> (
        match (node, rest) with
        | Leaf _, _ | _, [] -> conflict ()
        | Node sub, _ -> (t, Node (insert path rest leaf sub)) :: more)
      | (t, _) :: _ as l when compare_steps s t < 0 -> (s, fresh rest) :: l
      | x :: more -> x :: go more
      | [] -> [ (s, fresh rest) ]
    and fresh = function [] -> Leaf leaf | rest -> Node (insert path rest leaf []) in
    go nodes

(* in place: an array keeps the hole as null *)
let rec update_node c filters where node (v : Bson.t) : Bson.t =
  match node with
  | Leaf f -> f c v
  | Node children -> (
    match v with
    | Document fields ->
      let changed = ref false in
      let update children k v =
        match List.find_opt (function Name (n, _), _ -> String.equal n k | _ -> false) children with
        | None -> v
        | Some (_, node) ->
          let w = update_node c filters (k :: where) node v in
          if w != v then changed := true;
          w
      in
      let kept = List.filter_map (fun ((k, v) as f) -> match update children k v with w when w == missing -> None | w -> if w == v then Some f else Some (k, w)) fields in
      let made = create c filters where (List.filter (function Name (n, _), _ -> Option.is_none (Bson.field n fields) | _ -> true) children) in
      if made = [] && not !changed then v else Document (kept @ made)
    | Array elements -> update_array c filters where children v elements
    | v when v == missing -> ( match create c filters where children with [] -> missing | fields -> Document fields)
    | v -> (
      match create c filters where children with
      | [] -> v
      | (k, _) :: _ -> refuse 28 "Cannot create field '%s' in element {%s: %s}" k (match where with w :: _ -> w | [] -> "") (Bson.to_string v)))

and create c filters where children =
  List.filter_map
    (fun (s, node) ->
      match s with
      | Name (k, _) -> ( match update_node c filters (k :: where) node missing with v when v == missing -> None | v -> Some (k, v))
      | Matched when c.position = None -> refuse 2 "The positional operator did not find the match needed from the query."
      | _ -> refuse 2 "The path '%s' must exist in the document in order to apply array updates." (String.concat "." (List.rev where)))
    children

and update_array c filters where children v elements =
  let a = Array.of_list elements in
  let changed = ref false in
  let set i node =
    let old = a.(i) in
    match update_node c filters (string_of_int i :: where) node old with
    | w when w == old -> ()
    | w ->
      changed := true;
      a.(i) <- (if w == missing then Null else w)
  in
  let beyond = ref [] in
  let at i node =
    if i < Array.length a then set i node
    else
      match update_node c filters (string_of_int i :: where) node missing with
      | v when v == missing -> ()
      | v ->
        if i - Array.length a > 1_500_000 then refuse 2 "can't backfill more than 1500000 elements";
        beyond := (i, v) :: !beyond
  in
  List.iter
    (fun (s, node) ->
      match s with
      | Name (_, i) when i >= 0 -> at i node
      | Name (k, _) ->
        if update_node c filters (k :: where) node missing != missing then
          refuse 28 "Cannot create field '%s' in element {%s: %s}" k (match where with w :: _ -> w | [] -> "") (Bson.to_string v)
      | Matched -> ( match c.position with Some i -> at i node | None -> refuse 2 "The positional operator did not find the match needed from the query.")
      | Every -> Array.iteri (fun i _ -> set i node) a
      | Filtered name ->
        let test = List.assoc name filters in
        Array.iteri (fun i e -> if test e then set i node) a)
    children;
  if !beyond <> [] then begin
    let length = 1 + List.fold_left (fun n (i, _) -> max n i) 0 !beyond in
    Array (List.init length (fun i -> if i < Array.length a then a.(i) else Option.value ~default:Bson.Null (List.assoc_opt i !beyond)))
  end
  else if !changed then Array (Array.to_list a)
  else v

(* ---- compiling ------------------------------------------------------------------------ *)

let rename path (v : Bson.t) nodes =
  let target = match v with String s -> s | _ -> refuse 2 "The 'to' field for $rename must be a string: %s" path in
  if target = path then refuse 2 "The source and target field for $rename must differ: %s" path;
  let named p =
    let l = List.map (step p) (String.split_on_char '.' p) in
    if List.exists (function Name _ -> false | _ -> true) l then refuse 2 "The source and target field for $rename must not be dynamic: %s" p;
    l
  in
  let from = named path and into = named target in
  let rec source (steps : step list) (v : Bson.t) =
    match (steps, v) with
    | [], v -> v
    | Name (k, _) :: rest, Document d -> ( match Bson.field k d with Some v -> source rest v | None -> missing)
    | _, Array _ -> refuse 2 "The source field cannot be an array element, '%s'" path
    | _ -> missing
  in
  insert path from (fun _ _ -> missing) nodes
  |> insert target into (fun c old -> match source from c.doc with v when v == missing -> old | v -> v)

let filters specs =
  List.map
    (fun spec ->
      let selector = Matcher.compile spec in
      match Matcher.fields selector with
      | Some [ name ] -> (name, fun e -> Matcher.matches selector (Document [ (name, e) ]))
      | _ -> refuse 9 "Error parsing array filter :: caused by :: Expected a single top-level field name")
    specs

let compile ?filters:(specs = []) ?vars (update : Bson.t) =
  let now = match Option.bind vars (List.assoc_opt "NOW") with Some { contents = Bson.Date ms } -> fun () -> ms | _ -> fun () -> !Calendar.now () in
  match update with
  | Array stages -> Pipeline (Aggregate.update ?vars stages)
  | Document (((first, _) :: _) as operators) when Bson.is_operator_key first ->
    let add nodes (name, (v : Bson.t)) =
      if not (Bson.is_operator_key name) then
        refuse 9 "Unknown modifier: %s. Expected a valid update modifier or pipeline-style update specified as an array" name;
      match v with
      | Document fields ->
        List.fold_left
          (fun nodes (path, v) ->
            if name = "$rename" then rename path v nodes
            else insert path (List.map (step path) (String.split_on_char '.' path)) (operator ~now name v) nodes)
          nodes fields
      | v -> refuse 9 "Modifiers operate on fields but we found type %s instead. For example: {$mod: {<field>: ...}} not {%s: %s}" (kind v) name (Bson.to_string v)
    in
    let tree = List.fold_left add [] operators in
    let filters = filters specs in
    let rec check used = function
      | Leaf _ -> used
      | Node l ->
        List.fold_left
          (fun used (s, node) ->
            match s with
            | Filtered name ->
              if not (List.mem_assoc name filters) then refuse 2 "No array filter found for identifier '%s'" name;
              check (name :: used) node
            | _ -> check used node)
          used l
    in
    let used = check [] (Node tree) in
    List.iter (fun (name, _) -> if not (List.mem name used) then refuse 9 "The array filter for identifier '%s' was not used in the update" name) filters;
    let rec positional = function Leaf _ -> false | Node l -> List.exists (fun (s, n) -> s = Matched || positional n) l in
    Operators { tree; filters; positional = positional (Node tree) }
  | Document fields ->
    List.iter (fun (k, _) -> if Bson.is_operator_key k then refuse 52 "The dollar ($) prefixed field '%s' in '%s' is not allowed in the context of an update's replacement document." k k) fields;
    if specs <> [] then refuse 9 "arrayFilters may not be specified for a replacement";
    Replace fields
  | _ -> refuse 9 "Update argument must be either an object or an array"

let positional = function Operators { positional; _ } -> positional | _ -> false

let run c t (doc : Bson.t) : Bson.t =
  let id = Bson.get doc "_id" in
  let updated =
    match t with
    | Operators { tree; filters; _ } -> update_node c filters [] (Node tree) doc
    | Pipeline f -> (
      match (id, f doc) with
      | Some id, Document fields when not (List.mem_assoc "_id" fields) -> Document (("_id", id) :: fields)
      | _, doc -> doc)
    | Replace fields -> (
      match (id, List.assoc_opt "_id" fields) with
      | Some id, None -> Document (("_id", id) :: fields)
      | Some _, Some new_ -> Document (("_id", new_) :: List.remove_assoc "_id" fields)
      | None, _ -> Document fields)
  in
  if updated == doc then doc
  else begin
    (match (id, Bson.get updated "_id") with
     | Some a, Some b when Bson.equal a b -> ()
     | None, _ -> ()
     | Some a, _ -> refuse 66 "Performing an update on the path '_id' would modify the immutable field '_id' (%s)" (Bson.to_string a));
    if Bson.same updated doc then doc else updated
  end

let apply ?position t doc = run { doc; position; insert = false } t doc

(* what a selector says a new document must be *)
let seed selector =
  let rec set path v (fields : (string * Bson.t) list) =
    match path with
    | [] -> fields
    | [ k ] -> if List.mem_assoc k fields then refuse 54 "cannot infer query fields to set, path '%s' is matched twice" k else fields @ [ (k, v) ]
    | k :: rest -> (
      match List.assoc_opt k fields with
      | Some (Document sub) -> List.map (fun (l, w) -> (l, if l = k then Bson.Document (set rest v sub) else w)) fields
      | Some _ -> refuse 54 "cannot infer query fields to set, both paths of '%s' are matched" k
      | None -> fields @ [ (k, Document (set rest v [])) ])
  in
  let rec go fields = function
    | Matcher.Field (path, Eq v) | Field (path, In ([| v |], [])) -> set (String.split_on_char '.' path) v fields
    | And l -> List.fold_left go fields l
    | Or [ one ] -> go fields one
    | _ -> fields
  in
  go [] (Matcher.node selector)

let insert t selector : Bson.t =
  let seed = seed selector in
  match t with
  | Replace _ -> run { doc = Null; position = None; insert = true } t (Document (List.filter (fun (k, _) -> k = "_id") seed))
  | t ->
    let doc = Bson.Document seed in
    run { doc; position = None; insert = true } t doc
