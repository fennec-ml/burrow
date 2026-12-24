let split name =
  match List.rev (String.split_on_char '.' name) with
  | "$**" :: above -> (List.rev above, true)
  | parts -> (List.rev parts, false)

(* ---- which paths it stands for ----------------------------------------------------------------------------------- *)

let projection = "wildcardProjection"

(* the paths that are named, and whether they stay *)
let rec named above (v : Bson.t) =
  match v with Document fields -> List.concat_map (fun (name, v) -> named (above @ Path.names name) v) fields | v -> [ (above, Expr.truthy v) ]

let chosen v = List.sort compare (List.filter (( <> ) ([ "_id" ], false)) (named [] v))
let rec is_in above path = match (above, path) with [], _ -> true | a :: above, b :: path -> String.equal a b && is_in above path | _, [] -> false

(* Those that are named stay, or all others do. The [_id] can be either beside both. *)
let are_kept paths = List.exists snd (match List.filter (fun (path, _) -> path <> [ "_id" ]) paths with [] -> paths | others -> others)

(* An ordinary field has a place of its own in the index, and is not among those of the wildcard. *)
let check_apart ordinary paths =
  let keeps = are_kept paths in
  let said = List.filter_map (fun (path, keep) -> if keep = keeps then Some path else None) paths in
  let one field =
    let name = String.concat "." field in
    match List.find_opt (fun path -> is_in path field) said with
    | Some path when keeps ->
      let both = "Index Key and Wildcard Projection cannot contain overlapping fields" in
      Refused.refuse 7246208 "%s, however '%s' index field is overlapping with '%s' wildcardProjection path" both name (String.concat "." path)
    | None when not keeps ->
      (* the number says whether MongoDB has come to the last one that is excluded *)
      let code = if List.exists (fun path -> compare path field > 0) said then 7246209 else 7246210 in
      Refused.refuse code "wildcardProjection paths must exclude all regular index fields, however '%s'is not excluded" name
    | _ -> ()
  in
  List.iter one (List.sort compare (List.map (String.split_on_char '.') ordinary))

let check_projection (v : Bson.t) =
  match v with
  | Document (_ :: _) -> (
    try ignore (Projection.choose v)
    with Refused.Refused (code, why) -> Refused.refuse code "Failed to parse projection: %s :: caused by :: %s" projection why)
  | Document [] -> Refused.refuse 9 "The '%s' field can't be an empty object" projection
  | v -> Refused.refuse 14 "The field '%s' must be a non-empty object, but got %s" projection (Schema.type_name v)

let check keys options =
  let is_one (name, v) = snd (split name) && match (v : Bson.t) with String _ -> false | _ -> true in
  let wildcards, ordinary = List.partition is_one keys in
  let one (v : Bson.t) =
    if wildcards = [] then Refused.refuse 2 "The field '%s' is only allowed in 'wildcard' indexes" projection;
    (match v with
     | Document (_ :: _) when not (List.mem_assoc "$**" wildcards) ->
       Refused.refuse 9 "The field '%s' is only allowed when 'key' is {\"$**\": ±1}" projection
     | _ -> ());
    check_projection v;
    check_apart (List.map fst ordinary) (named [] v);
    [ (projection, v) ]
  in
  Option.fold ~none:[] ~some:one (List.assoc_opt projection options)

type t = { paths : (string list * bool) list; keeps : bool; shape : Projection.t }

let make name options =
  let fields =
    match (fst (split name), List.assoc_opt projection options) with
    | [], None -> []
    | [], Some v -> Bson.fields v
    | above, _ -> [ (String.concat "." above, Bson.Int 1) ]
  in
  let fields = if List.exists (fun (name, _) -> Path.top name = "_id") fields then fields else fields @ [ ("_id", Bson.Int 0) ] in
  let paths = named [] (Document fields) in
  { paths; keeps = are_kept paths; shape = Projection.choose (Document fields) }

let has t path =
  let names = String.split_on_char '.' path in
  List.exists (fun (above, keep) -> keep = t.keeps && is_in above names) t.paths = t.keeps

let has_all_below t path = t.keeps || not (List.exists (fun (left_out, keep) -> (not keep) && is_in (String.split_on_char '.' path) left_out) t.paths)

let tops t =
  let top (path, keep) = if keep then Some (List.hd path) else None in
  if t.keeps then Some (List.sort_uniq String.compare (List.filter_map top t.paths)) else None

(* ---- what it has of a document -------------------------------------------------------------------------------------- *)

let array = 1
let nested = 2
let long = 4

let note path what noted =
  match List.assoc_opt path noted with
  | Some known when known lor what = known -> noted
  | Some known -> (path, known lor what) :: List.remove_assoc path noted
  | None -> (path, what) :: noted

(* An object is told by what is in it, unless that is nothing to which a path can lead. So whatever is there has an entry, at its own path or below. *)
let values t doc =
  let values = ref [] and noted = ref [] in
  let enter path v = values := (path, v) :: !values and note path what = noted := note path what !noted in
  let rec fields before l = List.iter (fun (name, v) -> Pace.step (); if not (String.contains name '.') then value (before ^ name) v) l
  and value path (v : Bson.t) =
    match v with
    | Array [] -> note path array; enter path Path.empty
    | Array elements -> note path array; List.iter (element path) elements
    | v -> inside path v
  and element path (v : Bson.t) =
    Pace.step ();
    match v with Array _ -> note path nested; enter path v | v -> inside path v
  and inside path (v : Bson.t) =
    match v with
    | Document l ->
      let before = !values in
      fields (path ^ ".") l;
      if !values == before then enter path v
    | v -> enter path v
  in
  fields "" (Bson.fields (Projection.apply t.shape doc));
  (!values, !noted)

(* An update leaves the others as they were, and where they were. A name that is there twice, once changed and once not, has the entries of both. *)
let differing before after =
  let rec go same a b before after =
    match (before, after) with
    | (n, v) :: before, (m, w) :: after when String.equal n m ->
      if v == w then go (n :: same) a b before after else go same ((n, v) :: a) ((m, w) :: b) before after
    | _ -> (same, List.rev_append a before, List.rev_append b after)
  in
  let before = Bson.fields before and after = Bson.fields after in
  let same, a, b = go [] [] [] before after in
  let changed = Hashtbl.create 8 in
  List.iter (fun (name, _) -> Hashtbl.replace changed name ()) (List.rev_append a b);
  if List.exists (Hashtbl.mem changed) same then (before, after) else (a, b)

(* ---- where it has them ----------------------------------------------------------------------------------------------- *)

type place = { at : string list; arrays : int; cut : bool }

let is_found : Bson.t -> bool = function Null | Document (_ :: _) | Array (_ :: _) -> false | _ -> true

(* A number can be the name of a field, or lead to an element of an array, whose number no entry has. If that is an array itself it is in the index as
   one value, and nobody finds there what is in it. A path that ends with an empty name leads to more than what is called so, see Path.is_over. *)
let place t path ~known =
  let is what path = known path land what <> 0 and is_number name = (Path.parse name).index >= 0 in
  let rec go before ~after bit arrays = function
    | [] -> Some { at = List.sort_uniq String.compare before; arrays; cut = List.exists (is long) before }
    | name :: names ->
      let is_number = after <> `Nothing && is_number name in
      let opened = if is_number then List.filter (is array) before else [] in
      if (is_number && after = `Number) || List.exists (is nested) opened || List.compare_length_with before 64 > 0 then None
      else
        let there = List.map (fun path -> if after = `Nothing then name else path ^ "." ^ name) before in
        let arrays = if List.exists (is array) there then arrays lor bit else arrays in
        go (opened @ there) ~after:(if is_number then `Number else `Name) (Path.next bit) arrays names
  in
  match go [ "" ] ~after:`Nothing 1 0 (String.split_on_char '.' path) with
  | Some place when List.for_all (has t) place.at && not (path = "" || String.ends_with ~suffix:"." path) -> Some place
  | _ -> None

(* ---- what somebody asks for --------------------------------------------------------------------------------------------- *)

(* the conditions for which a mongod would look into an index at all *)
let asks : Selector.condition -> bool = function Size _ | Bits _ | Place _ | Near _ | Never -> false | _ -> true

let rec asked (node : Selector.node) =
  match node with
  (* an array that lies in another one *)
  | Field (_, Element { inner = Itself conditions; _ }) when List.exists (function Selector.Element _ -> true | _ -> false) conditions -> []
  | Field (name, condition) -> of_condition name condition
  | And nodes | Or nodes | Nor nodes -> List.concat_map asked nodes
  | Doc { known = Some node; _ } -> asked node
  | Text _ | Doc _ -> []

and of_condition name (condition : Selector.condition) =
  match condition with
  | Element { inner = Within test; _ } -> of_test name test
  | Element { inner = Itself conditions; _ } | Not conditions -> if List.exists asks conditions then [ name ] else []
  | condition -> if asks condition then [ name ] else []

and of_test name : Selector.test -> string list = function
  | At { path; condition; _ } -> of_condition (name ^ "." ^ Path.to_string path) condition
  | All tests | Any tests | Not_all tests | None_of tests -> List.concat_map (of_test name) tests
  | Whole _ | Value _ | Asks _ | Runs _ -> []
