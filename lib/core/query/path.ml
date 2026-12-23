type t = { name : string; index : int; rest : t option }

let index_of s =
  let n = String.length s in
  if n = 0 || n > 9 || (n > 1 && s.[0] = '0') || not (String.for_all (fun c -> c >= '0' && c <= '9') s) then -1
  else int_of_string s

let is_reference name = name = "$ref" || name = "$id" || name = "$db"

let names path =
  if path = "" then Refused.refuse 40352 "FieldPath cannot be constructed with empty string";
  if String.ends_with ~suffix:"." path then Refused.refuse 40353 "FieldPath must not end with a '.'";
  let names = String.split_on_char '.' path in
  let check name =
    if name = "" then Refused.refuse 15998 "FieldPath field names may not be empty strings: '%s'" path;
    if Bson.is_operator_key name && not (is_reference name) then Refused.refuse 16410 "FieldPath field names may not start with '$': '%s'" path
  in
  List.iter check names;
  names

let parse path =
  let rec go = function
    | [] -> None
    | name :: rest -> Some { name; index = index_of name; rest = go rest }
  in
  Option.get (go (String.split_on_char '.' path))

let rec exists path ~open_last ~missing test (v : Bson.t) =
  match v with
  | Document fields -> in_fields path ~open_last ~missing test fields
  | Array elements -> in_elements path ~open_last ~missing test 0 elements
  | _ -> missing

and in_fields path ~open_last ~missing test = function
  | [] -> missing
  | (k, v) :: more ->
    if not (String.equal k path.name) then in_fields path ~open_last ~missing test more
    else (
      match path.rest with
      | Some rest -> exists rest ~open_last ~missing test v
      | None -> ( match v with Array elements when open_last -> List.exists test elements || test v | _ -> test v))

and in_elements path ~open_last ~missing test i = function
  | [] -> false
  | v :: more -> element path ~open_last ~missing test i v || in_elements path ~open_last ~missing test (i + 1) more

and element path ~open_last ~missing test i (v : Bson.t) =
  (match v with Document fields -> in_fields path ~open_last ~missing test fields | _ -> false)
  || i = path.index
     &&
     match (path.rest, v) with
     | None, _ -> test v
     | Some rest, (Document _ | Array _) -> exists rest ~open_last ~missing test v
     | Some _, _ -> false

let alone = -1 and nowhere = -2

let first test l =
  let rec go i = function [] -> nowhere | v :: more -> if test v then i else go (i + 1) more in
  go 0 l

(* An element that a number in the path leads to was named, not found; the search goes on inside of it. *)
let rec position path ~missing ~at_end (v : Bson.t) =
  match v with
  | Document fields -> (
    match (Bson.field path.name fields, path.rest) with
    | None, _ -> missing
    | Some v, None -> at_end ~opened:true v
    | Some v, Some rest -> position rest ~missing ~at_end v)
  | Array elements ->
    let named i (e : Bson.t) =
      match (path.rest, e) with
      | _ when i <> path.index -> nowhere
      | None, _ -> at_end ~opened:false e
      | Some rest, (Document _ | Array _) -> position rest ~missing ~at_end e
      | Some _, _ -> nowhere
    in
    let rec go i = function
      | [] -> nowhere
      | e :: more ->
        if (match e with Bson.Document _ -> position path ~missing ~at_end e | _ -> nowhere) <> nowhere then i
        else ( match named i e with found when found <> nowhere -> found | _ -> go (i + 1) more)
    in
    go 0 elements
  | _ -> missing

let rec get_from path (v : Bson.t) =
  match v with
  | Document fields -> (
    match (Bson.field path.name fields, path.rest) with Some v, Some rest -> get_from rest v | found, _ -> found)
  | _ -> None

let top path = match String.index_opt path '.' with Some i -> String.sub path 0 i | None -> path
let get doc path = if String.contains path '.' then get_from (parse path) doc else Bson.get doc path

(* made at run time: a constant could be shared with others *)
let empty = Bson.Array (Sys.opaque_identity [])

let rec keys path (v : Bson.t) f =
  match v with
  | Document fields -> (
    match (Bson.field path.name fields, path.rest) with
    | None, _ -> f None
    | Some v, Some rest -> keys rest v f
    | Some (Array (_ :: _ as elements)), None -> List.iter (fun v -> f (Some v)) elements
    | Some (Array []), None -> f (Some empty)
    | found, None -> f found)
  | Array [] -> f None
  | Array elements -> (
    (* a number means the element, unless the elements are documents that have such a field *)
    match if path.index < 0 then None else List.nth_opt elements path.index with
    | Some v when not (List.exists (fun e -> Bson.get e path.name <> None) elements) -> (
      match (path.rest, v) with
      | Some rest, _ -> keys rest v f
      | None, Array (_ :: _ as inner) -> List.iter (fun v -> f (Some v)) inner
      | None, Array [] -> f (Some empty)
      | None, _ -> f (Some v))
    | _ -> List.iter (fun v -> match (v : Bson.t) with Document _ -> keys path v f | _ -> f None) elements)
  | _ -> f None
