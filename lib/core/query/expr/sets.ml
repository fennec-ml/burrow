open Term
module Table = Fold.Table

let table = Fold.table

(* of equal numbers of different types the first, as in MongoDB. Which one [List.sort_uniq] keeps depends on OCaml's version *)
let sorted compare l =
  let[@tail_mod_cons] rec once = function
    | a :: b :: rest when compare a b = 0 -> once (a :: rest)
    | a :: rest -> a :: once rest
    | [] -> []
  in
  once (Pace.sort compare l)

let unique collation l =
  if Option.is_none collation then sorted Bson.compare l
  else List.map snd (sorted (fun (a, _) (b, _) -> Bson.compare a b) (List.map (fun v -> (Collation.value collation v, v)) l))

let union collation op env terms =
  let[@tail_mod_cons] rec all = function
    | [] -> []
    | t :: rest -> ( match value env t with v when nothing v -> raise_notrace Exit | v -> let l = elements 17043 op v in l :: all rest)
  in
  match all terms with l -> Bson.Array (unique collation (List.concat_map Fun.id l)) | exception Exit -> Null

(* equal numbers can have different types: the ones of the smaller set stay *)
let intersection collation op env terms =
  let read v = unique collation (elements 17047 op v) in
  let common a b =
    let a, b = if List.compare_lengths b a < 0 then (b, a) else (a, b) in
    let b = table (Collation.values collation b) in
    List.filter (fun v -> Table.mem b (Collation.value collation v)) a
  in
  let rec go kept = function
    | [] -> Bson.Array kept
    | t :: rest -> ( match value env t with v when nothing v -> Null | v -> go (common kept (read v)) rest)
  in
  match terms with
  | [] -> Bson.Array []
  | first :: rest -> ( match value env first with v when nothing v -> Null | v -> go (read v) rest)

let difference collation op a b =
  if nothing a || nothing b then Bson.Null
  else
    let a = elements 17048 op a in
    let known = table (Collation.values collation (elements 17049 op b)) in
    let is_new v = let seen = Collation.value collation v in (not (Table.mem known seen)) && (Table.add known seen (); true) in
    Array (List.filter is_new a)

let is_subset c =
  let part, whole = two c in
  let part = seen c part and whole = seen c whole in
  (* what is constant is looked at before anything else *)
  let ahead = is_constant whole && not (is_constant part) in
  let table env = table (elements (if ahead then 17311 else 17042) c.op (value env whole)) in
  let table = if ahead then once c [ whole ] table else table in
  combine c [ part; whole ] (fun env ->
      let l = elements 17046 c.op (value env part) in
      bool (List.for_all (Table.mem (table env)) l))

(* All are held against one, and the first that is not equal ends it: against the first constant, or else the first of all. *)
let equal c =
  let terms = List.map (seen c) (all c) in
  if List.compare_length_with terms 2 < 0 then wrong_count 17045 c.op "two arguments or more" terms;
  let one = Option.value ~default:(List.hd terms) (List.find_opt is_constant terms) in
  let set t = once c [ t ] (fun env -> sorted Bson.compare (elements (if is_constant t then 5887502 else 17044) c.op (value env t))) in
  let one = set one and others = List.map set (List.filter (fun t -> t != one) terms) in
  let same env = let one = one env in bool (List.for_all (fun set -> List.equal Bson.equal one (set env)) others) in
  if List.for_all is_constant terms then combine c [] (fun _ -> same nowhere) else Computed same

let find : string -> (call -> t) option = function
  | "$setUnion" -> Some (fun c -> nary In_any_order (union (collation c)) c)
  | "$setIntersection" -> Some (fun c -> nary In_any_order (intersection (collation c)) c)
  | "$setDifference" -> Some (fun c -> binary (difference (collation c)) c)
  | "$setIsSubset" -> Some is_subset
  | "$setEquals" -> Some equal
  | "$allElementsTrue" -> Some (unary (fun op v -> bool (List.for_all truthy (elements 17040 op v))))
  | "$anyElementTrue" -> Some (unary (fun op v -> bool (List.exists truthy (elements 17041 op v))))
  | _ -> None
