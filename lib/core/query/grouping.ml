type fold = Count of int | Sum of Path.t | Average of Path.t | Min of Path.t | Max of Path.t | First of Path.t | Last of Path.t
type t = { by : Path.t list; folds : fold list; id : Bson.t option list -> Bson.t; names : string list }

let field : Bson.t -> Path.t option = function
  | String s when String.length s > 1 && s.[0] = '$' && s.[1] <> '$' -> Some (Path.parse (String.sub s 1 (String.length s - 1)))
  | _ -> None

let fold (spec : Bson.t) =
  let of_field make v = Option.map (fun path -> make path) (field v) in
  match spec with
  | Document [ ("$count", _) ] -> Some (Count 1)
  | Document [ ("$sum", Int n) ] when Bson.is_int32 n -> Some (Count n)
  | Document [ ("$sum", v) ] -> of_field (fun p -> Sum p) v
  | Document [ ("$avg", v) ] -> of_field (fun p -> Average p) v
  | Document [ ("$min", v) ] -> of_field (fun p -> Min p) v
  | Document [ ("$max", v) ] -> of_field (fun p -> Max p) v
  | Document [ ("$first", v) ] -> of_field (fun p -> First p) v
  | Document [ ("$last", v) ] -> of_field (fun p -> Last p) v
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

let document t ~by results : Bson.t = Document (("_id", t.id by) :: List.combine t.names results)
