type fold = Count of int | Sum of Path.t | Average of Path.t | Min of Path.t | Max of Path.t | First of Path.t | Last of Path.t
type t = { by : Path.t list; folds : fold list; id : Bson.t list -> Bson.t; names : string list }

(* what is no path is left to Expr *)
let field (v : Bson.t) =
  match v with
  | String s when String.length s > 1 && s.[0] = '$' ->
    let parts = String.split_on_char '.' (String.sub s 1 (String.length s - 1)) in
    if List.exists (fun part -> part = "" || part.[0] = '$') parts then None else Some (Path.parse (String.sub s 1 (String.length s - 1)))
  | _ -> None

let fold (spec : Bson.t) =
  let of_field make v = Option.map (fun path -> make path) (field v) in
  match spec with
  | Document [ ("$count", Document []) ] -> Some (Count 1)
  | Document [ ("$sum", Int n) ] when Bson.is_int32 n -> Some (Count n)
  | Document [ ("$sum", v) ] -> of_field (fun p -> Sum p) v
  | Document [ ("$avg", v) ] -> of_field (fun p -> Average p) v
  | Document [ ("$min", v) ] -> of_field (fun p -> Min p) v
  | Document [ ("$max", v) ] -> of_field (fun p -> Max p) v
  | Document [ ("$first", v) ] -> of_field (fun p -> First p) v
  | Document [ ("$last", v) ] -> of_field (fun p -> Last p) v
  | _ -> None

let all f l = let found = List.filter_map f l in if List.compare_lengths found l = 0 then Some found else None

let by (id : Bson.t) =
  match id with
  | Null | Bool _ | Int _ -> Some ([], fun _ -> id)
  | String _ -> Option.map (fun path -> ([ path ], List.hd)) (field id)
  | Document (_ :: _ as parts) when not (List.exists (fun (name, _) -> name = "" || name.[0] = '$' || String.contains name '.') parts) ->
    Option.map (fun paths -> (paths, fun values -> Bson.Document (List.map2 (fun (name, _) v -> (name, v)) parts values))) (all (fun (_, v) -> field v) parts)
  | _ -> None

let of_group id outputs =
  let named (name, _) = name <> "" && name.[0] <> '$' && not (String.contains name '.') in
  match (by id, all (fun (_, spec) -> fold spec) outputs) with
  | Some (by, id), Some folds when List.for_all named outputs -> Some { by; folds; id; names = List.map fst outputs }
  | _ -> None

let of_stages (stages : Bson.t list) =
  match stages with
  | Document [ ("$group", Document (("_id", id) :: outputs)) ] :: rest when not (List.mem_assoc "_id" outputs) -> Option.map (fun t -> (t, rest)) (of_group id outputs)
  | Document [ ("$sortByCount", (String _ as id)) ] :: rest ->
    let by_count = Bson.Document [ ("$sort", Document [ ("count", Int (-1)) ]) ] in
    Option.map (fun t -> (t, by_count :: rest)) (of_group id [ ("count", Document [ ("$count", Document []) ]) ])
  | _ -> None

let document t ~by results : Bson.t = Document (("_id", t.id by) :: List.combine t.names results)
