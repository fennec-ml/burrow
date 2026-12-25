type ranking = Accumulator.ranking = First_ones | Last_ones | Least_ones | Greatest_ones

type fold = Accumulator.what =
  | Sum of Expr.t
  | Average of Expr.t
  | Min of Expr.t
  | Max of Expr.t
  | First of Expr.t
  | Last of Expr.t
  | Push of Expr.t
  | Add_to_set of Expr.t
  | Deviation_of_all of Expr.t
  | Deviation_of_some of Expr.t
  | Ranked of { ranking : ranking; most : int; order : (Expr.t * int) list; value : Expr.t; single : bool }
  | Shares of { input : Expr.t; shares : float list; single : bool }
  | Other

type id = Constant of Bson.t | Itself | Fields of string list | Left_out
type t = { by : Expr.t list; folds : fold list; id : id; names : string list }

let count = function
  | Sum e -> ( match Expr.constant e with Some (Int n) when Bson.is_int32 n -> Some n | _ -> None)
  | _ -> None

(* the values to group by, and the [_id] that they make *)
let by (group : Group.t) =
  if Option.is_some (Expr.constant group.id) then ([], Constant (group.key (Document [])))
  else match Expr.parts group.id with None -> ([ group.id ], Itself) | Some parts -> (List.map snd parts, Fields (List.map fst parts))

(* One with very many fields is made where others can go on in between, for a whole document is done at a time. *)
let few l = List.compare_length_with l 200 <= 0

let of_group (group : Group.t) =
  let outputs = Array.to_list group.outputs and by, id = by group in
  let folds = List.map (fun (_, (a : Accumulator.t)) -> a.what) outputs in
  let is_other = function Other -> true | _ -> false in
  if few outputs && few by && not (List.exists is_other folds) then Some { by; folds; id; names = List.map fst outputs } else None

let of_count name = { by = []; folds = [ Sum (Expr.compile (Int 1)) ]; id = Left_out; names = [ name ] }

(* ---- one document of each group ---------------------------------------------------------------------- *)

type single = { by : string list; order : (string * int) list; apart : string list; elements : bool; counted : bool }

let of_values field = { by = [ field ]; order = []; apart = []; elements = true; counted = false }
let turned = List.map (fun (name, dir) -> (name, -dir))

(* a field that is there for itself *)
let path e = match Expr.names e with Some (_ :: _ as names) -> Some (String.concat "." names) | _ -> None
let all f l = let found = List.filter_map f l in if List.compare_lengths found l = 0 then Some found else None

(* the order in which the first document is what this asks for, and whether it has to be the last one that comes *)
let counts ~sort ((what : fold), (spec : Bson.t)) =
  let by v = match v with Bson.Document [ ("sortBy", Bson.Document keys); ("output", _) ] | Document [ ("output", _); ("sortBy", Document keys) ] -> Some keys | _ -> None in
  let direction (name, dir) = match Num.to_int64 dir with Some 1L -> Some (name, 1) | Some -1L -> Some (name, -1) | _ -> None in
  let sorted v = Option.bind (by v) (all direction) in
  let ends e dir how = Option.map (fun path -> ([ (path, dir) ], how)) (path e) in
  match (what, spec) with
  | First _, _ -> Some (sort, `First)
  | Last _, _ -> Some (turned sort, `Last)
  | Max e, _ -> ends e (-1) `Any
  | Min e, _ -> ends e 1 `Nulls
  | _, Document [ ("$top", v) ] -> Option.map (fun order -> (order, `Any)) (sorted v)
  | _, Document [ ("$bottom", v) ] -> Option.map (fun order -> (turned order, `Any)) (sorted v)
  | _ -> None

let single ~sort (group : Group.t) : (single * [ `First | `Last ]) option =
  let outputs = List.map (fun (_, (a : Accumulator.t)) -> a.what) (Array.to_list group.outputs) in
  let specs = List.filter_map (function "_id", _ -> None | _, spec -> Some spec) (Bson.fields group.spec) in
  let nulls = function [ (name, _) ], `Nulls -> [ name ] | _ -> [] in
  let counting, others = List.partition (fun (what, _) -> Option.is_some (count what)) (List.combine outputs specs) in
  let counted = counting <> [] and values, _ = by group in
  if not (few outputs && few values) then None
  else
    match (all path values, all (counts ~sort) others) with
    | Some (_ :: _ as names), Some asked when List.for_all (fun p -> not (Path.has_number (Path.parse p))) names && not (counted && Option.is_none (of_group group)) -> (
      let by = List.sort_uniq String.compare names in
      let apart = if Option.is_none (path group.id) then by else [] in
      match asked with
      | [] -> Some ({ by; order = []; apart; elements = false; counted }, `First)
      | ((order, _) as first) :: more ->
        let last = List.exists (fun (_, how) -> how = `Last) asked and first_of = List.exists (fun (_, how) -> how = `First) asked in
        if List.exists (fun (other, _) -> other <> order) more || (last && first_of) then None
        else Some ({ by; order; apart = apart @ List.concat_map nulls (first :: more); elements = false; counted }, if last then `Last else `First))
    | _ -> None
