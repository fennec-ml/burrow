open Refused

type node =
  | Keep
  | Drop
  | Compute of Expr.t
  | Tree of (string * node) list
  | Slice of int option * int
  | Element of (Bson.t -> bool)
  | Matched

type mode = Include | Exclude | Add
type t = { mode : mode; tree : (string * node) list }

let none = { mode = Exclude; tree = [] }

let rec insert tree path node =
  match path with
  | [] -> tree
  | [ name ] -> if List.mem_assoc name tree then refuse 31250 "Path collision at %s" name else tree @ [ (name, node) ]
  | name :: rest -> (
    match List.assoc_opt name tree with
    | None -> tree @ [ (name, Tree (insert [] rest node)) ]
    | Some (Tree sub) -> List.map (fun (k, n) -> if k = name then (k, Tree (insert sub rest node)) else (k, n)) tree
    | Some _ -> refuse 31249 "Path collision at %s" name)

let split path =
  let parts = String.split_on_char '.' path in
  if List.mem "" parts then refuse 40352 "FieldPath cannot be constructed with empty string: '%s'" path;
  parts

let slice (v : Bson.t) =
  let whole v = match Num.to_int64 v with Some n -> Int64.to_int n | None -> refuse 28667 "$slice needs whole numbers" in
  match v with
  | Array [ skip; n ] ->
    let n = whole n in
    if n <= 0 then refuse 28724 "$slice limit must be positive";
    Slice (Some (whole skip), n)
  | v -> Slice (None, whole v)

(* with nothing to compute from, only what does not exist can be refused like this *)
let exists op = match Expr.compile (Document [ (op, Null) ]) with exception Refused (168, _) -> false | _ | (exception Refused _) -> true

(* every leaf of the specification with its path, {a: {b: 1}} being {"a.b": 1} *)
let rec leaves ?vars ~add prefix (fields : (string * Bson.t) list) =
  List.concat_map
    (fun (name, (v : Bson.t)) ->
      if Bson.is_operator_key name then refuse 16410 "FieldPath field names may not start with '$': %s" name;
      let matched = (not add) && String.ends_with ~suffix:".$" name in
      let name = if matched then String.sub name 0 (String.length name - 2) else name in
      let path = prefix @ split name in
      match v with
      | _ when matched -> [ (path, Matched) ]
      | (Bool _ | Int _ | Int64 _ | Float _ | Decimal128 _) when not add -> [ (path, if Expr.truthy v then Keep else Drop) ]
      | Document [ ("$slice", ((Int _ | Int64 _ | Float _ | Array [ (Int _ | Int64 _ | Float _); _ ]) as v)) ] when not add -> [ (path, slice v) ]
      | Document [ ("$elemMatch", v) ] when not add -> [ (path, Element (Matcher.element ?vars v)) ]
      | Document [ (op, _) ] when Bson.is_operator_key op ->
        if not (exists op) then refuse 31325 "Unknown expression %s" op;
        [ (path, Compute (Expr.compile ?vars v)) ]
      | Document (_ :: _ as sub) -> leaves ?vars ~add path sub
      | Document [] when not add -> refuse 51270 "An empty sub-projection is not a valid value"
      | v -> [ (path, Compute (Expr.compile ?vars v)) ])
    fields

let tree leaves = List.fold_left (fun t (path, node) -> insert t path node) [] leaves

let compile ?vars (spec : Bson.t) =
  match spec with
  | Document [] -> none
  | Document fields ->
    let leaves = leaves ?vars ~add:false [] fields in
    let ids, others = List.partition (fun (path, _) -> path = [ "_id" ]) leaves in
    let any p l = List.exists (fun (_, n) -> p n) l in
    let drops = any (function Drop -> true | _ -> false) others in
    let includes = any (function Keep | Compute _ | Element _ | Matched -> true | _ -> false) others in
    if drops && includes then refuse 31254 "Cannot do exclusion and inclusion in one projection";
    let mode =
      if drops then Exclude
      else if includes || any (function Keep | Compute _ -> true | _ -> false) ids then Include
      else Exclude
    in
    let ids = match (mode, ids) with Include, [] -> [ ([ "_id" ], Keep) ] | Include, [ (_, Drop) ] -> [] | Exclude, [ (_, Keep) ] -> [] | _ -> ids in
    { mode; tree = tree (ids @ others) }
  | _ -> refuse 14 "a projection must be an object"

let add_fields ?vars (spec : Bson.t) =
  match spec with
  | Document (_ :: _ as fields) -> { mode = Add; tree = tree (leaves ?vars ~add:true [] fields) }
  | _ -> refuse 40272 "$addFields specification stage must be a non-empty object"

let remove names = { mode = Exclude; tree = tree (List.map (fun n -> (split n, Drop)) names) }

let rec computes = function Compute _ -> true | Tree t -> List.exists (fun (_, n) -> computes n) t | _ -> false
let rec take n = function x :: l when n > 0 -> x :: take (n - 1) l | _ -> []
let rec drop n = function _ :: l when n > 0 -> drop (n - 1) l | l -> l

let cut skip n l =
  let len () = List.length l in
  match skip with
  | Some s -> take n (drop (if s < 0 then max 0 (len () + s) else s) l)
  | None -> if n >= 0 then take n l else drop (max 0 (len () + n)) l

let missing = Fold.missing

let rec fields ~root ~position mode tree kvs =
  let kept =
    List.filter_map
      (fun ((k, v) as field) ->
        match List.assoc_opt k tree with
        | None -> if mode = Include then None else Some field
        | Some (Compute _) when mode = Include -> None
        | Some n -> ( match node ~root ~position mode n v with w when w == missing -> None | w -> if w == v then Some field else Some (k, w)))
      kvs
  in
  if not (List.exists (fun (_, n) -> computes n) tree) then kept
  else
    let made =
      List.filter_map
        (fun (k, n) ->
          let wanted = match n with Compute _ when mode = Include -> true | n -> computes n && Option.is_none (Bson.field k kvs) in
          if not wanted then None
          else match node ~root ~position mode n missing with v when v == missing -> None | v -> Some (k, v))
        tree
    in
    (* a computed _id stays in front *)
    let ids, made = if mode = Include then List.partition (fun (k, _) -> k = "_id") made else ([], made) in
    ids @ kept @ made

and node ~root ~position mode n (v : Bson.t) =
  match (n, v) with
  | Keep, _ -> v
  | Drop, _ -> missing
  | Compute e, _ -> Expr.run e root
  | Tree tree, Document kvs -> Document (fields ~root ~position mode tree kvs)
  | Tree tree, Array l ->
    let makes = computes n in
    Array
      (List.filter_map
         (fun (v : Bson.t) ->
           match v with
           | Document _ | Array _ -> Some (node ~root ~position mode n v)
           | _ when makes -> Some (Bson.Document (fields ~root ~position mode tree []))
           | v -> if mode = Include then None else Some v)
         l)
  | Tree tree, v ->
    if computes n then Document (fields ~root ~position mode tree []) else if mode = Include then missing else v
  | Slice (skip, n), Array l -> Array (cut skip n l)
  | Slice _, v -> v
  | Element test, Array l -> ( match List.find_opt test l with Some e -> Array [ e ] | None -> missing)
  | Element _, _ -> missing
  | Matched, Array l -> (
    match Option.bind position (List.nth_opt l) with
    | Some e -> Array [ e ]
    | None -> refuse 51246 "Executor error during find command :: caused by :: positional operator '.$' couldn't find a matching element in the array")
  | Matched, v -> v

let apply ?position t (doc : Bson.t) =
  if t.mode <> Include && List.is_empty t.tree then doc
  else match doc with Document kvs -> Document (fields ~root:doc ~position t.mode t.tree kvs) | v -> v

let rec has_matched = function Matched -> true | Tree t -> List.exists (fun (_, n) -> has_matched n) t | _ -> false
let positional t = List.exists (fun (_, n) -> has_matched n) t.tree

let fields t =
  if t.mode <> Include || List.exists (fun (_, n) -> computes n) t.tree then None else Some (List.map fst t.tree)

let shows t name =
  match (t.mode, List.assoc_opt name t.tree) with Include, n -> Option.is_some n | _, Some Drop -> false | _ -> true
