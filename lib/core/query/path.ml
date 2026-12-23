type t = { name : string; index : int; rest : t option }

let index_of s =
  let n = String.length s in
  if n = 0 || n > 9 || (n > 1 && s.[0] = '0') || not (String.for_all (fun c -> c >= '0' && c <= '9') s) then -1
  else int_of_string s

let is_reference name = name = "$ref" || name = "$id" || name = "$db"

let check_name name =
  if name = "" then Refused.refuse 15998 "FieldPath field names may not be empty strings";
  if Bson.is_operator_key name && not (is_reference name) then Refused.refuse 16410 "FieldPath field names may not start with '$': '%s'" name;
  if String.contains name '\000' then Refused.refuse 16411 "FieldPath field names may not contain null bytes: %S" name

let is_longer path ~than = String.length path >= than && List.compare_length_with (String.split_on_char '.' path) than > 0
let most = 200
let check_length path = if is_longer path ~than:255 then Refused.refuse 10396001 "Field paths cannot contain more than 255 '.'"

let names ?(most = most) path =
  if path = "" then Refused.refuse 40352 "FieldPath cannot be constructed with empty string";
  if String.ends_with ~suffix:"." path then Refused.refuse 40353 "FieldPath must not end with a '.'";
  if is_longer path ~than:most then Refused.refuse 15 "FieldPath is too long";
  let names = String.split_on_char '.' path in
  List.iter check_name names;
  names

let parse path =
  let rec go = function
    | [] -> None
    | name :: rest -> Some { name; index = index_of name; rest = go rest }
  in
  Option.get (go (String.split_on_char '.' path))

let rec to_string path = match path.rest with None -> path.name | Some rest -> path.name ^ "." ^ to_string rest
let rec unnumbered path = { path with index = -1; rest = Option.map unnumbered path.rest }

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
  match (v, path.rest) with
  | Document _, Some rest when i = path.index -> along_all [ path; rest ] ~open_last ~missing test v
  | Document fields, _ -> in_fields path ~open_last ~missing test fields || (i = path.index && test v)
  | _, None -> i = path.index && test v
  | Array _, Some rest -> i = path.index && exists rest ~open_last ~missing test v
  | _, Some _ -> false

(* An element that has fields goes on with the number in the path as its own and as the name of one of them. Where that happens in
   what it leads to again, and again there, the ways become more than anyone can try. So all that lead through a value go on
   together. *)
and along_all paths ~open_last ~missing test (v : Bson.t) =
  let on = List.filter_map (fun p -> p.rest) and end_here = List.exists (fun p -> Option.is_none p.rest) in
  match (paths, v) with
  | [], _ -> false
  | [ path ], _ -> exists path ~open_last ~missing test v
  | _, Document fields ->
    let leads name =
      match Bson.field name fields with
      | None -> missing
      | Some v ->
        let here = List.filter (fun p -> String.equal p.name name) paths in
        (end_here here && (match v with Array elements when open_last -> List.exists test elements || test v | _ -> test v))
        || along_all (on here) ~open_last ~missing test v
    in
    List.exists leads (List.sort_uniq String.compare (List.map (fun p -> p.name) paths))
  | _, Array elements ->
    let leads i (e : Bson.t) =
      let here = List.filter (fun p -> p.index = i) paths in
      (end_here here && test e)
      ||
      match e with
      | Document _ -> along_all (List.filter (fun p -> not (List.memq p paths)) (on here) @ paths) ~open_last ~missing test e
      | Array _ -> along_all (on here) ~open_last ~missing test e
      | _ -> false
    in
    let rec go i = function [] -> false | e :: more -> leads i e || go (i + 1) more in
    go 0 elements
  | _ -> missing

let alone = -1 and nowhere = -2

let first test l =
  let rec go i = function [] -> nowhere | v :: more -> if test v then i else go (i + 1) more in
  go 0 l

(* An element that a number in the path leads to was named, not found; the search goes on inside of it. *)
let rec position path ~holds ~missing ~at_end (v : Bson.t) =
  match v with
  | Document fields -> (
    match (Bson.field path.name fields, path.rest) with
    | None, _ -> missing
    | Some v, None -> at_end ~opened:true v
    | Some v, Some rest -> position rest ~holds ~missing ~at_end v)
  | Array elements ->
    let named i (e : Bson.t) =
      match (path.rest, e) with
      | _ when i <> path.index -> nowhere
      | None, _ -> at_end ~opened:false e
      | Some rest, (Document _ | Array _) -> position rest ~holds ~missing ~at_end e
      | Some _, _ -> nowhere
    in
    let rec go i = function
      | [] -> nowhere
      | e :: more ->
        if match e with Bson.Document _ -> holds path e | _ -> false then i
        else ( match named i e with found when found <> nowhere -> found | _ -> go (i + 1) more)
    in
    go 0 elements
  | _ -> missing

let rec find path (v : Bson.t) =
  match v with
  | Document fields -> (
    match (Bson.field path.name fields, path.rest) with Some v, Some rest -> find rest v | found, _ -> found)
  | _ -> None

let top path = match String.index_opt path '.' with Some i -> String.sub path 0 i | None -> path
let get doc path = if String.contains path '.' then find (parse path) doc else Bson.get doc path

(* made at run time: a constant could be shared with others *)
let empty = Bson.Array (Sys.opaque_identity [])

let rec keys path (v : Bson.t) f =
  match v with
  | Document fields -> ( match Bson.field path.name fields with Some v -> behind path v f | None -> f None)
  | Array [] -> f None
  | Array elements when path.index >= 0 -> ( match List.nth_opt elements path.index with Some v -> behind path v f | None -> f None)
  | Array elements -> List.iter (fun v -> match (v : Bson.t) with Document _ -> keys path v f | _ -> f None) elements
  | _ -> f None

and behind path v f =
  match (path.rest, v) with
  | Some rest, _ -> keys rest v f
  | None, Array [] -> f (Some empty)
  | None, Array elements -> List.iter (fun v -> f (Some v)) elements
  | None, _ -> f (Some v)

(* Where one of several paths has led: to a value, to nothing, or to an array, in whose elements the [rest] goes on. The array
   is the one that the names from [start] to [rest] lead to in the element with this number, or in the document (-1). *)
type place = Value of Bson.t | Nothing | Opens of { elements : Bson.t list; rest : t option; start : t option; element : int; whole : bool }

let rec follow start element path (v : Bson.t) =
  match (v, path) with
  | Array elements, rest -> Opens { elements; rest; start; element; whole = false }
  | _, None -> Value v
  | Document fields, Some p -> ( match Bson.field p.name fields with Some v -> follow start element p.rest v | None -> Nothing)
  | _ -> Nothing

let place path doc = let path = Some path in follow path (-1) path doc

(* [bit] is the one for the value behind the next name *)
let rec arrays bit path (v : Bson.t) =
  match v with Document fields -> ( match Bson.field path.name fields with Some v -> arrays_at bit path.rest v | None -> 0) | _ -> 0

and arrays_at bit rest (v : Bson.t) =
  match (v, rest) with
  | Array _, None -> bit
  | Array elements, Some path ->
    let numbered = match List.nth_opt elements path.index with Some e -> arrays_at (2 * bit) path.rest e | None | (exception Invalid_argument _) -> 0 in
    List.fold_left (fun found e -> found lor arrays (2 * bit) path e) (bit lor numbered) elements
  | v, Some path -> arrays (2 * bit) path v
  | _, None -> 0

let arrays = arrays 1

let same_array a b =
  match (a, b) with
  | Opens a, Opens b ->
    let rec same p q =
      match (p, q) with
      | _ when p == a.rest || q == b.rest -> p == a.rest && q == b.rest
      | Some p, Some q -> String.equal p.name q.name && same p.rest q.rest
      | _ -> false
    in
    a.element = b.element && same a.start b.start
  | _ -> true

(* An element is not opened again. One that the path names by its number at the end stays whole, whichever element is asked. *)
let enter elements = function
  | (Value _ | Nothing) as place -> fun _ _ -> place
  | Opens { rest = None; whole; _ } -> fun _ e -> Value (if whole then Array elements else e)
  | Opens { rest = Some p as path; _ } -> (
    let numbered = if p.index < 0 then None else List.nth_opt elements p.index in
    let there =
      match Option.fold ~none:Nothing ~some:(follow p.rest p.index p.rest) numbered with
      | Opens o when p.rest = None -> Opens { o with whole = true }
      | place -> place
    in
    fun i e ->
      match match e with Bson.Document fields -> Bson.field p.name fields | _ -> None with
      | None -> there
      | Some v when numbered = None -> follow path i p.rest v
      | Some _ -> Refused.refuse 16746 "Ambiguous field name found in array: '%s' is a field of an element, and an element" p.name)

(* without an array on the way, which most documents have not *)
let rec straight path (v : Bson.t) =
  match v with
  | Document fields -> (
    match (Bson.field path.name fields, path.rest) with
    | Some (Array _), _ -> raise_notrace Exit
    | Some v, None -> v
    | Some v, Some rest -> straight rest v
    | None, _ -> Bson.Null)
  | _ -> Bson.Null

let tuples ?(sparse = false) ~parallel paths doc =
  let rec expand places =
    match List.find_opt (function Opens _ -> true | Value _ | Nothing -> false) places with
    | Some (Opens { elements; _ } as first) ->
      if not (List.for_all (same_array first) places) then Refused.refuse parallel "cannot index parallel arrays, nor sort by them";
      let empty = function Opens { rest = None; _ } -> Value empty | Opens _ -> Nothing | place -> place in
      if elements = [] then expand (List.map empty places)
      else
        let enter = List.map (enter elements) places in
        List.concat_map Fun.id (List.mapi (fun i e -> expand (List.map (fun enter -> enter i e) enter)) elements)
    | _ when sparse && List.for_all (fun place -> place = Nothing) places -> []
    | _ -> [ List.map (function Value v -> v | Nothing | Opens _ -> Bson.Null) places ]
  in
  match if sparse then raise_notrace Exit else List.map (fun path -> straight path doc) paths with
  | values -> [ values ]
  | exception Exit -> expand (List.map (fun path -> place path doc) paths)

let rec put names v (doc : Bson.t) : Bson.t =
  match names with
  | [] -> v
  | name :: rest ->
    let[@tail_mod_cons] rec go = function
      | [] -> [ (name, (put [@tailcall false]) rest v Null) ]
      | (k, old) :: more when String.equal k name -> (k, (put [@tailcall false]) rest v old) :: more
      | field :: more -> field :: go more
    in
    Document (go (Bson.fields doc))
