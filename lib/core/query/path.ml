type t = { name : string; index : int; rest : t option }

(* a number that no array has so many elements for *)
let beyond = 999_999_999

let index_of ~digits s =
  let n = String.length s in
  if n = 0 || not (String.for_all (fun c -> c >= '0' && c <= '9') s) then -1
  else if n > 9 || (n > 1 && s.[0] = '0') then if digits then beyond else -1
  else int_of_string s

let is_reference name = name = "$ref" || name = "$id" || name = "$db"

(* what a mongod puts into documents itself *)
let is_known = function "$recordId" | "$sortKey" | "$searchSortValues" | "$searchScore" | "$searchRootDocumentId" -> true | name -> is_reference name

let check_name ?(alone = false) ?(of_ = "Consider using $getField or $setField for a field path with '.' or '$'.") name =
  let refuse code why = Refused.refuse code "%s :: caused by :: FieldPath field names may not %s." of_ why in
  if name = "" then refuse 15998 "be empty strings";
  if Bson.is_operator_key name && not (is_known name) then refuse 16410 ("start with '$', given '" ^ name ^ "'");
  if String.contains name '\000' then refuse 16411 "contain null bytes";
  if alone && String.contains name '.' then refuse 16412 ("contain '.', given '" ^ name ^ "'")

let is_longer path ~than = String.length path >= than && List.compare_length_with (String.split_on_char '.' path) than > 0
let most = 200
let check_length path = if is_longer path ~than:255 then Refused.refuse 10396001 "Field paths cannot contain more than 255 '.'"

let names ?(most = most) path =
  if path = "" then Refused.refuse 40352 "FieldPath cannot be constructed with empty string";
  if String.ends_with ~suffix:"." path then Refused.refuse 40353 "FieldPath must not end with a '.'.";
  if is_longer path ~than:most then Refused.refuse 15 "FieldPath is too long";
  let names = String.split_on_char '.' path in
  List.iter (fun name -> check_name name) names;
  names

let parse ?(digits = false) path =
  if String.contains path '\000' then Refused.refuse 9527900 "a path with a zero byte, which is in no name: %S" path;
  let rec go = function
    | [] -> None
    | name :: rest -> Some { name; index = index_of ~digits name; rest = go rest }
  in
  Option.get (go (String.split_on_char '.' path))

let rec under names path = match names with [] -> path | name :: names -> Some { name; index = -1; rest = under names path }
let of_names names = match under names None with Some path -> path | None -> invalid_arg "Path.of_names"

let rec compare a b =
  match (String.compare a.name b.name, a.rest, b.rest) with
  | 0, None, None -> Int.compare a.index b.index
  | 0, Some a, Some b -> compare a b
  | 0, None, Some _ -> -1
  | 0, Some _, None -> 1
  | c, _, _ -> c

let rec to_string path = match path.rest with None -> path.name | Some rest -> path.name ^ "." ^ to_string rest
let rec unnumbered path = { path with index = -1; rest = Option.map unnumbered path.rest }
let rec has_number path = path.index >= 0 || Option.fold ~none:false ~some:has_number path.rest

(* A path that ends with a dot has no name behind it. So it leads to an array, but not into it. *)
let is_over path = path.name = "" && path.rest = None

(* the fields from the one called [name] on *)
let rec from name = function (k, _) :: more when not (Bson.same_name k name) -> from name more | rest -> rest

let rec is_one test i = function [] -> false | v :: rest -> Pace.at i; test v || is_one test (i + 1) rest
let at_end ~open_last test (v : Bson.t) = (match v with Array elements when open_last -> is_one test 0 elements | _ -> false) || test v

let rec exists path ~open_last ~missing test (v : Bson.t) =
  match v with
  | Document fields -> (
    match (from path.name fields, path.rest) with
    | [], _ -> missing
    | (_, v) :: _, Some rest -> exists rest ~open_last ~missing test v
    | (_, v) :: _, None -> at_end ~open_last test v)
  | Array _ when is_over path -> at_end ~open_last test v
  | Array elements -> Pace.step (); in_elements path ~open_last ~missing test 0 elements
  | _ -> missing

and in_elements path ~open_last ~missing test i = function
  | [] -> false
  | v :: more -> Pace.at i; element path ~open_last ~missing test i v || in_elements path ~open_last ~missing test (i + 1) more

and element path ~open_last ~missing test i (v : Bson.t) =
  match (v, path.rest) with
  | Document _, Some rest when i = path.index -> along_all [ path; rest ] ~open_last ~missing test v
  | Document _, _ -> exists path ~open_last ~missing test v || (i = path.index && test v)
  | _, None -> i = path.index && test v
  | Array _, Some rest -> i = path.index && exists rest ~open_last ~missing test v
  | _, Some _ -> false

(* An element that has fields goes on with the number in the path as its own and as the name of one of them. Where that happens in
   what it leads to again, and again there, the ways become more than anyone can try. So all that lead through a value go on
   together. *)
and along_all paths ~open_last ~missing test (v : Bson.t) =
  let end_here = List.exists (fun p -> p.rest = None) and on = List.filter_map (fun p -> p.rest) in
  match (paths, v) with
  | ([] | [ _ ]), _ -> List.exists (fun path -> exists path ~open_last ~missing test v) paths
  | _, Document fields ->
    let leads path =
      match from path.name fields with
      | [] -> missing
      | (_, v) :: _ ->
        let here = List.filter (fun p -> String.equal p.name path.name) paths in
        List.hd here == path && ((end_here here && at_end ~open_last test v) || along_all (on here) ~open_last ~missing test v)
    in
    List.exists leads paths
  | _, Array elements ->
    let over, paths = List.partition is_over paths in
    let leads i (e : Bson.t) =
      let here = List.filter (fun p -> p.index = i) paths in
      (end_here here && test e)
      ||
      match e with
      | Document _ -> along_all (List.filter (fun p -> not (List.memq p paths)) (on here) @ paths) ~open_last ~missing test e
      | Array _ -> along_all (on here) ~open_last ~missing test e
      | _ -> false
    in
    let rec go i = function [] -> false | e :: more -> Pace.at i; leads i e || go (i + 1) more in
    Pace.step ();
    (over <> [] && at_end ~open_last test v) || go 0 elements
  | _ -> missing

(* What Path.exists has to say, one way after the other. *)
let%fixture rec exists_of_paths (path : t) ~open_last ~missing test (v : Bson.t) =
  match v with
  | Document fields -> (
    match (Bson.field path.name fields, path.rest) with
    | None, _ -> missing
    | Some v, Some rest -> exists_of_paths rest ~open_last ~missing test v
    | Some (Array l as v), None when open_last -> List.exists test l || test v
    | Some v, None -> test v)
  | Array elements ->
    let element i (e : Bson.t) =
      (match e with Document _ -> exists_of_paths path ~open_last ~missing test e | _ -> false)
      || i = path.index
         && match (path.rest, e) with
            | None, _ -> test e
            | Some rest, (Document _ | Array _) -> exists_of_paths rest ~open_last ~missing test e
            | Some _, _ -> false
    in
    List.exists Fun.id (List.mapi element elements)
  | _ -> missing

let%test_unit "ways that fork lead where each of them would [budget 250ms: 100,000 documents by chance]" =
  Random.init 5;
  let name () = string_of_int (Random.int 2) in
  let rec value depth : Bson.t =
    match if depth = 0 then 0 else Random.int 5 with
    | 0 -> Int (Random.int 3)
    | 1 | 2 -> Document (List.sort_uniq (fun (a, _) (b, _) -> Stdlib.compare a b) (List.init (1 + Random.int 2) (fun _ -> (name (), value (depth - 1)))))
    | _ -> Array (List.init (Random.int 3) (fun _ -> value (depth - 1)))
  in
  let found = ref 0 in
  for _ = 1 to 100_000 do
    let v = value 6 and text = String.concat "." (List.init (1 + Random.int 5) (fun _ -> name ())) in
    let open_last = Random.bool () and missing = Random.int 4 = 0 and path = parse text in
    let test v = v = Bson.Int 0 in
    let expected = exists_of_paths path ~open_last ~missing test v in
    if expected then incr found;
    if exists path ~open_last ~missing test v <> expected then Hunt_unit.fail (Printf.sprintf "%s in %s: %b" text (Bson.to_string v) expected)
  done;
  Hunt_unit.check (Printf.sprintf "both answers are frequent: %d" !found) (!found > 10_000 && !found < 90_000)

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
  | Array _ when is_over path -> at_end ~opened:true v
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
let tops paths = List.sort_uniq String.compare (List.map top paths)
let meets a b = let a = a ^ "." and b = b ^ "." in String.starts_with ~prefix:a b || String.starts_with ~prefix:b a

(* no field has this name *)
let kind = "\000"
let kind_of path = path ^ "." ^ kind

type tree = Nothing | All | Part of { name : string; inside : tree; others : tree }

let few = 64

(* In their order those with the same first name lie together. Behind a number who knows whether it is an element or a field, and a path that ends with a dot leads
   to the array itself: there it is all. *)
let tree paths =
  let ends = function [] -> true | next :: _ -> next = "" || index_of ~digits:true next >= 0 in
  let rec split name below = function (first :: rest) :: more when String.equal first name -> split name (rest :: below) more | others -> (below, others) in
  let rec grow = function
    | [] -> Nothing
    | (name :: _) :: _ as paths when name <> kind ->
      let below, others = split name [] paths in
      Part { name; inside = (if List.exists ends below || List.compare_length_with below few > 0 then All else grow below); others = grow others }
    | _ :: more -> grow more
  in
  if List.compare_length_with (tops paths) few > 0 then All
  else grow (List.sort_uniq (List.compare String.compare) (List.map (String.split_on_char '.') paths))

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

(* Each name has a bit, but there are only as many as an int has everywhere. An array behind the last of them is told by all of them. *)
let bits = 30
let next bit = if bit land (1 lsl (bits - 1)) <> 0 then -1 else 2 * bit
let rec last path = match path.rest with None -> 1 | Some rest -> next (last rest)

(* [bit] is the one for the value behind the next name *)
let rec arrays bit path (v : Bson.t) =
  match v with Document fields -> ( match Bson.field path.name fields with Some v -> arrays_at bit path.rest v | None -> 0) | _ -> 0

and arrays_at bit rest (v : Bson.t) =
  match (v, rest) with
  | Array _, None -> bit
  | Array elements, Some path ->
    let numbered = match List.nth_opt elements path.index with Some e -> arrays_at (next bit) path.rest e | None | (exception Invalid_argument _) -> 0 in
    List.fold_left (fun found e -> found lor arrays (next bit) path e) (bit lor numbered) elements
  | v, Some path -> arrays (next bit) path v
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

let name_of = function
  | Value _ | Nothing -> ""
  | Opens { start; rest; element; _ } ->
    let rec last = function Some p when p.rest != rest -> last p.rest | Some p -> p.name | None -> "" in
    if start == rest then string_of_int element else last start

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
      | Some _ ->
        Refused.refuse 16746
          "Ambiguous field name found in array (do not use numeric field names in embedded elements in an array), field: '%s' for array: %s" p.name
          (Message.value (Document (List.mapi (fun at e -> (string_of_int at, e)) elements))))

(* what most documents have: no array on the way, nor at the end *)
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
      Option.iter (fun other -> parallel (name_of other) (name_of first)) (List.find_opt (fun place -> not (same_array first place)) places);
      let empty = function Opens { rest = None; _ } -> Value empty | Opens _ -> Nothing | place -> place in
      Pace.step ();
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
      | (k, old) :: more when Bson.same_name k name -> (k, (put [@tailcall false]) rest v old) :: more
      | field :: more -> field :: go more
    in
    Document (go (Bson.fields doc))
