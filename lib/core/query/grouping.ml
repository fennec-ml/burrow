type fold =
  | Count of int
  | Sum of Path.t
  | Average of Path.t
  | Min of Path.t option
  | Max of Path.t option
  | First of Path.t option
  | Last of Path.t option

type t = { by : Path.t list; folds : fold list; id : Bson.t option list -> Bson.t; names : string list }

let field : Bson.t -> Path.t option = function
  | String s when String.length s > 1 && s.[0] = '$' && s.[1] <> '$' -> Some (Path.parse (String.sub s 1 (String.length s - 1)))
  | _ -> None

let fold (spec : Bson.t) =
  let of_field make v = Option.map make (field v) in
  let of_value make (v : Bson.t) = match v with String ("$$ROOT" | "$$CURRENT") -> Some (make None) | v -> of_field (fun path -> make (Some path)) v in
  match spec with
  | Document [ ("$count", _) ] -> Some (Count 1)
  | Document [ ("$sum", Int n) ] when Bson.is_int32 n -> Some (Count n)
  | Document [ ("$sum", v) ] -> of_field (fun p -> Sum p) v
  | Document [ ("$avg", v) ] -> of_field (fun p -> Average p) v
  | Document [ ("$min", v) ] -> of_value (fun p -> Min p) v
  | Document [ ("$max", v) ] -> of_value (fun p -> Max p) v
  | Document [ ("$first", v) ] -> of_value (fun p -> First p) v
  | Document [ ("$last", v) ] -> of_value (fun p -> Last p) v
  | _ -> None

let all f l = let found = List.filter_map f l in if List.compare_lengths found l = 0 then Some found else None

(* the values to group by, and the [_id] that they make *)
let by (id : Bson.t) =
  let one v make = Option.map (fun path -> ([ path ], fun values -> make (Option.value ~default:Bson.Null (List.hd values)))) (field v) in
  match id with
  | Null | Bool _ | Int _ -> Some ([], fun _ -> id)
  | String _ -> one id Fun.id
  | Document ((name, _) :: _) when Bson.is_operator_key name -> None
  | Document [ (name, v) ] -> one v (fun v -> Bson.Document [ (name, v) ])
  | Document parts ->
    let part (name, _) v = Option.map (fun v -> (name, v)) v in
    let id values = Bson.Document (List.filter_map Fun.id (List.map2 part parts values)) in
    Option.map (fun paths -> (paths, id)) (all (fun (_, v) -> field v) parts)
  | _ -> None

(* One with very many fields is made where others can go on in between, for a whole document is done at a time. *)
let few l = List.compare_length_with l 200 <= 0

let of_group : Bson.t -> t option = function
  | Document (("_id", id) :: outputs) when few outputs && few (Bson.fields id) -> (
    match (by id, all (fun (_, spec) -> fold spec) outputs) with
    | Some (by, id), Some folds -> Some { by; folds; id; names = List.map fst outputs }
    | _ -> None)
  | _ -> None

(* ---- one document of each group ---------------------------------------------------------------------- *)

type single = { by : string list; order : (string * int) list; apart : string list; elements : bool; counted : bool }

let of_values field = { by = [ field ]; order = []; apart = []; elements = true; counted = false }
let turned = List.map (fun (name, dir) -> (name, -dir))

(* the order in which the first document is what this asks for, and whether it has to be the last one that comes *)
let counts ~sort (spec : Bson.t) =
  let by v = match v with Bson.Document [ ("sortBy", Bson.Document keys); ("output", _) ] | Document [ ("output", _); ("sortBy", Document keys) ] -> Some keys | _ -> None in
  let direction (name, dir) = match Num.to_int64 dir with Some 1L -> Some (name, 1) | Some -1L -> Some (name, -1) | _ -> None in
  let sorted v = Option.bind (by v) (all direction) in
  match spec with
  | Document [ ("$first", _) ] -> Some (sort, `First)
  | Document [ ("$last", _) ] -> Some (turned sort, `Last)
  | Document [ ("$top", v) ] -> Option.map (fun order -> (order, `Any)) (sorted v)
  | Document [ ("$bottom", v) ] -> Option.map (fun order -> (turned order, `Any)) (sorted v)
  | Document [ ("$max", String s) ] -> Option.map (fun _ -> ([ (String.sub s 1 (String.length s - 1), -1) ], `Any)) (field (String s))
  | Document [ ("$min", String s) ] -> Option.map (fun _ -> ([ (String.sub s 1 (String.length s - 1), 1) ], `Nulls)) (field (String s))
  | _ -> None

let single ~sort (spec : Bson.t) : (single * [ `First | `Last ]) option =
  match spec with
  | Document (("_id", id) :: outputs) when few outputs && few (Bson.fields id) -> (
    let names = List.map (fun (path : Path.t) -> Path.to_string path) in
    let nulls = function [ (name, _) ], `Nulls -> [ name ] | _ -> [] in
    let counting, others = List.partition (fun (_, spec) -> match fold spec with Some (Count _) -> true | _ -> false) outputs in
    let counted = counting <> [] in
    match (by id, all (fun (_, spec) -> counts ~sort spec) others) with
    | Some ((_ :: _ as by), _), Some asked when List.for_all (fun p -> not (Path.has_number p)) by && not (counted && of_group spec = None) -> (
      let by = List.sort_uniq String.compare (names by) in
      let apart = match id with String _ -> [] | _ -> by in
      match asked with
      | [] -> Some ({ by; order = []; apart; elements = false; counted }, `First)
      | ((order, _) as first) :: more ->
        let last = List.exists (fun (_, how) -> how = `Last) asked and first_of = List.exists (fun (_, how) -> how = `First) asked in
        if List.exists (fun (other, _) -> other <> order) more || (last && first_of) then None
        else Some ({ by; order; apart = apart @ List.concat_map nulls (first :: more); elements = false; counted }, if last then `Last else `First))
    | _ -> None)
  | _ -> None

let document t ~by results : Bson.t = Document (("_id", t.id by) :: List.combine t.names results)
