open Refused

type condition =
  | Eq of Bson.t
  | Lt of Bson.t
  | Lte of Bson.t
  | Gt of Bson.t
  | Gte of Bson.t
  | In of Bson.t array * Pattern.t list
  | Regex of Pattern.t
  | Exists
  | Type of int list
  | Size of int
  | Mod of { divisor : int64; remainder : int64 }
  | Bits of { set : bool; all : bool; at : int list }
  | Not of condition list
  | Element of { inner : inner; test : Bson.t -> bool }
  | Place of Geo.t
  | Near of Geo.centre
  | Never

and inner = Itself of condition list | Within of test

and test =
  | At of { path : Path.t; opens : bool; missing : bool; holds : Bson.t -> bool; condition : condition }
  | All of test list
  | Any of test list
  | Not_all of test list
  | None_of of test list
  | Whole of (Bson.t -> bool)

type node =
  | Field of string * condition
  | And of node list
  | Or of node list
  | Nor of node list
  | Doc of (Bson.t -> bool)

(* ---- a value against a condition --------------------------------------------- *)

let is_nan : Bson.t -> bool = function Float f -> Float.is_nan f | Decimal128 "NaN" -> true | _ -> false

(* a range holds values of its own type only, unless it is bounded by the ends of the order *)
let comparable (bound : Bson.t) v =
  match bound with Min_key | Max_key -> true | _ -> Bson.type_rank v = Bson.type_rank bound

let ordered bound v = comparable bound v && not (Bson.type_rank bound = Bson.type_rank v && (is_nan v || is_nan bound))
let below bound v = ordered bound v && Bson.compare v bound < 0
let above bound v = ordered bound v && Bson.compare v bound > 0

let mem values v =
  let rec go lo hi =
    lo < hi
    &&
    let mid = (lo + hi) / 2 in
    match Bson.compare v (Array.unsafe_get values mid) with 0 -> true | c -> if c < 0 then go lo mid else go (mid + 1) hi
  in
  go 0 (Array.length values)

let integer (v : Bson.t) =
  match v with
  | Int n -> Some (Int64.of_int n)
  | Int64 n -> Some n
  | Float f when Float.is_integer f && Float.abs f < 9e18 -> Some (Int64.of_float f)
  | Decimal128 _ -> (
    match Bson.as_float v with Some f when Float.is_integer f && Float.abs f < 9e18 -> Some (Int64.of_float f) | _ -> None)
  | _ -> None

let truncated v =
  match integer v with
  | Some _ as n -> n
  | None -> ( match Bson.as_float v with Some f when Float.abs f < 9e18 -> Some (Int64.of_float f) | _ -> None)

(* what bit a value has at a position, if it has bits *)
let bit (v : Bson.t) : (int -> bool) option =
  match v with
  | Binary { data; _ } -> Some (fun p -> p / 8 < String.length data && Char.code data.[p / 8] lsr (p land 7) land 1 = 1)
  | _ -> Option.map (fun n p -> Int64.logand (Int64.shift_right n (min p 63)) 1L = 1L) (integer v)

let matches_pattern p (v : Bson.t) =
  match v with
  | String s | Symbol s -> Pattern.matches p s
  | Regex { pattern; options } -> Pattern.source p = (pattern, options)
  | _ -> false

let rec holds_one condition v =
  match condition with
  | Eq x -> Bson.equal x v
  | Lt x -> below x v
  | Gt x -> above x v
  | Lte x -> below x v || Bson.equal x v
  | Gte x -> above x v || Bson.equal x v
  | In (values, patterns) -> mem values v || List.exists (fun p -> matches_pattern p v) patterns
  | Regex p -> matches_pattern p v
  | Exists -> true
  | Type codes -> List.mem (Schema.type_code v) codes
  | Size n -> ( match v with Array l -> List.compare_length_with l n = 0 | _ -> false)
  | Mod { divisor; remainder } -> ( match truncated v with Some n -> Int64.rem n divisor = remainder | None -> false)
  | Bits { set; all; at } -> (
    match bit v with
    | Some bit -> if all then List.for_all (fun p -> bit p = set) at else List.exists (fun p -> bit p = set) at
    | None -> false)
  | Not conditions -> not (holds conditions v)
  | Element { test; _ } -> ( match v with Array l -> List.exists test l | _ -> false)
  | Place p -> p.holds v
  | Near _ | Never -> false

and holds conditions v = List.for_all (fun c -> holds_one c v) conditions

(* a missing field is null to a comparison *)
let holds_missing = function (Eq _ | Lt _ | Lte _ | Gt _ | Gte _ | In _) as c -> holds_one c Null | _ -> false
let opens = function Exists | Size _ | Element _ | Place _ | Near _ -> false | _ -> true

(* ---- what MongoDB makes of a selector before it asks ----------------------------

   That shows in what $ stands for, and in what an upsert takes from the selector. [And []] is met by every document and
   [Or []] by none. *)

let rec simplify node =
  match node with
  | Field (path, c) -> (
    match (foregone c, c) with
    | Some true, _ -> And []
    | Some false, _ -> Or []
    | None, In ([| v |], []) -> Field (path, Eq v)
    | None, _ -> node)
  | And l -> (
    let others, ands = List.partition_map (fun n -> match simplify n with And l -> Right l | n -> Left n) l in
    match others @ List.concat ands with
    | [ one ] -> one
    | l -> if List.exists (function Or [] -> true | _ -> false) l then Or [] else And l)
  | Or l -> (
    let others, ors = List.partition_map (fun n -> match simplify n with Or l -> Right l | n -> Left n) l in
    match others @ List.concat ors with
    | [ one ] -> one
    | Field (path, _) :: _ as l when List.for_all (function Field (p, (Eq _ | In _ | Regex _)) -> String.equal p path | _ -> false) l ->
      let values = List.concat_map (function Field (_, Eq v) -> [ v ] | Field (_, In (values, _)) -> Array.to_list values | _ -> []) l in
      let patterns = List.concat_map (function Field (_, Regex p) -> [ p ] | Field (_, In (_, patterns)) -> patterns | _ -> []) l in
      simplify (Field (path, In (Array.of_list (List.sort_uniq Bson.compare values), patterns)))
    | l -> if List.exists (function And [] -> true | _ -> false) l then And [] else Or l)
  | Nor l -> ( match simplify (Or l) with And [] -> Or [] | Or [] -> And [] | _ -> node)
  | Doc _ -> node

(* the answer of a condition that has the same one for every value *)
and foregone = function
  | Never | In ([||], []) -> Some false
  | Not l ->
    let answers = List.map foregone l in
    if List.mem (Some false) answers then Some true else if List.for_all (( = ) (Some true)) answers then Some false else None
  | Element { inner = Itself l; _ } when List.exists (fun c -> foregone c = Some false) l -> Some false
  | _ -> None

(* [$near] is about all the documents together, and no part of another condition *)
let misplaced () = refuse 2 "geo $near must be top-level expr"
let rec has_near = function Field (_, Near _) -> true | And l | Or l | Nor l -> List.exists has_near l | _ -> false

(* ---- reading a selector --------------------------------------------------------- *)

let truthy : Bson.t -> bool = function
  | Bool false | Null -> false
  | v -> ( match Bson.as_float v with Some 0. -> false | _ -> true)

let bits name (v : Bson.t) =
  let positions n = List.filter (fun i -> Int64.logand (Int64.shift_right_logical n i) 1L = 1L) (List.init 63 Fun.id) in
  match v with
  | Array l ->
    List.map (fun p -> match integer p with Some n when n >= 0L -> Int64.to_int n | _ -> refuse 2 "bit positions must be >= 0") l
  | Binary { data; _ } ->
    List.concat (List.init (String.length data) (fun i ->
        List.filter_map (fun b -> if Char.code data.[i] lsr b land 1 = 1 then Some ((i * 8) + b) else None) (List.init 8 Fun.id)))
  | _ -> ( match integer v with Some n when n >= 0L -> positions n | _ -> refuse 2 "%s takes an Array, a number, or a BinData" name)

let is_operators : Bson.t -> bool = function
  | Document ((k, _) :: _) -> Bson.is_operator_key k && not (List.mem k [ "$ref"; "$id"; "$db" ])
  | _ -> false

let in_ name (v : Bson.t) =
  match v with
  | Array l ->
    let values, patterns =
      List.partition_map
        (fun (v : Bson.t) ->
          match v with
          | Regex { pattern; options } -> Right (Pattern.compile ~options pattern)
          | v when is_operators v -> refuse 2 "cannot nest $ under %s" name
          | v -> Left v)
        l
    in
    In (Array.of_list (List.sort_uniq Bson.compare values), patterns)
  | _ -> refuse 2 "%s needs an array" name

let comparison name make (v : Bson.t) = match v with Regex _ -> refuse 2 "Can't have RegEx as arg to %s" name | v -> [ make v ]

let rec condition ?vars (v : Bson.t) =
  match v with
  | Document (((("$near" | "$nearSphere") as name), v) :: all) ->
    let known name = name = "$minDistance" || name = "$maxDistance" in
    List.iter (fun (name, _) -> if not (known name) then refuse 34413 "invalid argument in geo near query: %s" name) all;
    [ Near (Geo.centre ~all (name, v)) ]
  | Document operators when is_operators v -> List.concat_map (operator ?vars operators) operators
  | Regex { pattern; options } -> [ Regex (Pattern.compile ~options pattern) ]
  | v -> [ Eq v ]

and operator ?vars all (name, (v : Bson.t)) =
  match name with
  | "$eq" -> [ Eq v ]
  | "$ne" -> ( match v with Regex _ -> refuse 2 "Can't have regex as arg to $ne." | v -> [ Not [ Eq v ] ])
  | "$gt" -> comparison name (fun v -> Gt v) v
  | "$gte" -> comparison name (fun v -> Gte v) v
  | "$lt" -> comparison name (fun v -> Lt v) v
  | "$lte" -> comparison name (fun v -> Lte v) v
  | "$in" -> [ in_ name v ]
  | "$nin" -> [ Not [ in_ name v ] ]
  | "$exists" -> if truthy v then [ Exists ] else [ Not [ Exists ] ]
  | "$not" -> (
    match v with
    | Regex _ -> [ Not (of_value ?vars v) ]
    | Document (_ :: _) when is_operators v -> [ Not (of_value ?vars v) ]
    | _ -> refuse 2 "$not needs a regex or a document")
  | "$regex" -> (
    let options = match List.assoc_opt "$options" all with None -> None | Some (String s) -> Some s | Some _ -> refuse 2 "$options has to be a string" in
    match (v, options) with
    | String pattern, _ -> [ Regex (Pattern.compile ?options pattern) ]
    | Regex { pattern; options = own }, _ ->
      if own <> "" && options <> None then refuse 51074 "options set in both $regex and $options";
      [ Regex (Pattern.compile ~options:(Option.value ~default:own options) pattern) ]
    | _ -> refuse 2 "$regex has to be a string")
  | "$options" -> if List.mem_assoc "$regex" all then [] else refuse 2 "$options needs a $regex"
  | "$type" ->
    if v = Array [] then refuse 9 "$type must match at least one type";
    [ Type (Schema.type_codes v) ]
  | "$mod" -> (
    match v with
    | Array [ d; r ] -> (
      match (truncated d, truncated r) with
      | Some 0L, _ -> refuse 2 "divisor cannot be 0"
      | Some divisor, Some remainder -> [ Mod { divisor; remainder } ]
      | _ -> refuse 2 "malformed mod, divisor and remainder must be numbers")
    | _ -> refuse 2 "malformed mod, needs to be an array of a divisor and a remainder")
  | "$size" -> (
    match integer v with
    | Some n when n >= 0L -> [ Size (Int64.to_int n) ]
    | _ -> refuse 2 "Failed to parse $size. Expected a non-negative integer")
  | "$all" -> (
    match v with
    | Array [] -> [ Never ]
    | Array l ->
      List.concat_map
        (fun (v : Bson.t) ->
          match v with
          | Document [ ("$elemMatch", _) ] | Regex _ -> condition ?vars v
          | v when is_operators v -> refuse 2 "no $ expressions in $all"
          | v -> [ Eq v ])
        l
    | _ -> refuse 2 "$all needs an array")
  | "$elemMatch" -> (
    match v with
    | Document _ -> let inner = inner ?vars v in [ Element { inner; test = inside inner } ]
    | _ -> refuse 2 "$elemMatch needs an Object")
  | "$bitsAllSet" -> [ Bits { set = true; all = true; at = bits name v } ]
  | "$bitsAnySet" -> [ Bits { set = true; all = false; at = bits name v } ]
  | "$bitsAllClear" -> [ Bits { set = false; all = true; at = bits name v } ]
  | "$bitsAnyClear" -> [ Bits { set = false; all = false; at = bits name v } ]
  | ("$geoWithin" | "$within" | "$geoIntersects") when List.compare_length_with all 1 > 0 -> refuse 2 "%s stands alone in the conditions of a field" name
  | "$geoWithin" | "$within" -> [ Place (Geo.within v) ]
  | "$geoIntersects" -> [ Place (Geo.intersects v) ]
  | "$near" | "$nearSphere" -> refuse 2 "%s must come first in the conditions of a field" name
  | "$comment" -> []
  | _ -> refuse 2 "unknown operator: %s" name

and of_value ?vars v = match condition ?vars v with [ Near _ ] -> misplaced () | conditions -> conditions

and inner ?vars (v : Bson.t) =
  let logical = List.exists (fun k -> Bson.get v k <> None) [ "$and"; "$or"; "$nor"; "$expr" ] in
  if is_operators v && not logical then Itself (of_value ?vars v)
  else
    match read ?vars v with
    | node when has_near node -> misplaced ()
    | node when simplify node = Or [] -> Itself [ Never ]
    | node -> Within (prepare node)

and inside = function
  | Itself conditions -> holds conditions
  | Within test -> (
    function
    | Document _ as v -> passes test v
    (* as a document, an array has numbers for names *)
    | Array l -> passes test (Document (List.mapi (fun i v -> (string_of_int i, v)) l))
    | _ -> false)

and read ?vars (selector : Bson.t) =
  match selector with
  | Document [ one ] -> clause ?vars one
  | Document clauses -> And (List.map (clause ?vars) clauses)
  | _ -> refuse 14 "Expected field filter to be of type object"

and clause ?vars (name, (v : Bson.t)) =
  let list () =
    match v with
    | Array (_ :: _ as l) -> List.map (function Bson.Document _ as s -> read ?vars s | _ -> refuse 2 "%s entries need to be full objects" name) l
    | _ -> refuse 2 "%s must be a nonempty array" name
  in
  match name with
  | "$and" -> And (list ())
  | "$or" -> Or (list ())
  | "$nor" -> Nor (list ())
  | "$expr" ->
    let e = Expr.compile ?vars v in
    Doc (fun doc -> Expr.truthy (Expr.run e doc))
  | "$jsonSchema" -> Doc (Schema.compile v)
  | "$comment" -> And []
  | "$where" -> refuse 2 "$where runs JavaScript, which is not supported; $expr does most of what it is for"
  | "$text" -> refuse 27 "text index required for $text query"
  | _ when Bson.is_operator_key name -> refuse 2 "unknown top level operator: %s" name
  | _ -> ( match condition ?vars v with [ c ] -> Field (name, c) | cs -> And (List.map (fun c -> Field (name, c)) cs))

(* everything about a condition and its path is found out once *)
and prepare = function
  | Field (name, Not conditions) -> Not_all (List.map (fun c -> prepare (Field (name, c))) conditions)
  | Field (name, Near centre) -> let path = Path.parse name in Whole (fun doc -> Geo.is_in_range centre (fst (Geo.nearest centre path doc)))
  | Field (name, condition) ->
    At { path = Path.parse name; opens = opens condition; missing = holds_missing condition; holds = holds_one condition; condition }
  | And l -> All (List.map prepare l)
  | Or l -> Any (List.map prepare l)
  | Nor l -> None_of (List.map prepare l)
  | Doc test -> Whole test

and passes test doc =
  match test with
  | At { path; opens; missing; holds; _ } -> Path.exists path ~open_last:opens ~missing holds doc
  | All l -> passes_all l doc
  | Any l -> passes_any l doc
  | Not_all l -> not (passes_all l doc)
  | None_of l -> not (passes_any l doc)
  | Whole test -> test doc

and passes_all l doc = match l with [] -> true | t :: rest -> passes t doc && passes_all rest doc
and passes_any l doc = match l with [] -> false | t :: rest -> passes t doc || passes_any rest doc

type t = { node : node; test : test; selector : Bson.t; near : near option }
and near = { field : string; centre : Geo.centre; others : t }

let near_of selector node =
  let conjuncts = match simplify node with And l -> l | node -> [ node ] in
  let near, others = List.partition_map (function Field (name, Near centre) -> Left (name, centre) | n -> if has_near n then misplaced () else Right n) conjuncts in
  match near with
  | [ (field, centre) ] -> Some { field; centre; others = { node = And others; test = prepare (And others); selector; near = None } }
  | _ -> refuse 2 "Too many geoNear expressions"

let compile ?vars selector =
  let node = read ?vars selector in
  { node; test = prepare node; selector; near = (if has_near node then near_of selector node else None) }

let matches t doc = passes t.test doc
let node t = t.node
let simplified t = simplify t.node
let test t = t.test
let rec missing = function Not l -> not (List.for_all missing l) | c -> holds_missing c
let source t = t.selector
let near t = t.near
let condition v = condition v
let element ?vars v = inside (inner ?vars v)
let all = compile (Document [])
let is_all t = match t.node with And [] -> true | _ -> false
let schema = Schema.compile

let fields t =
  let exception Whole in
  let rec go acc = function
    | Field (_, (Never | Not [ Never ])) -> acc
    | Field (name, _) ->
      let top = Path.top name in
      if List.mem top acc then acc else top :: acc
    | And l | Or l | Nor l -> List.fold_left go acc l
    | Doc _ -> raise Whole
  in
  match go [] t.node with names -> Some names | exception Whole -> None

(* MongoDB asks the conditions of a selector in this order, and those of a kind by their path, however they are written. *)
let turn = function
  | Element { inner = Within _; _ } -> 0
  | Element _ -> 1
  | Size _ -> 2
  | Eq _ -> 3
  | Lte _ -> 4
  | Lt _ -> 5
  | Gt _ -> 6
  | Gte _ -> 7
  | Regex _ -> 8
  | Mod _ -> 9
  | Exists -> 10
  | In _ -> 11
  | Bits { set; all; _ } -> 12 + (if all then 0 else 2) + if set then 0 else 1
  | Type _ -> 16
  | Place _ | Near _ | Not _ | Never -> 17

(* What is asked last tells the place. *)
let position t =
  let at_end c ~opened (v : Bson.t) =
    let itself () = if holds_one c v then Path.alone else Path.nowhere in
    match (c, v) with
    | Element { test; _ }, Array l -> Path.first test l
    | Size _, _ -> itself ()
    | _, Array l when opened -> ( match Path.first (holds_one c) l with i when i = Path.nowhere -> itself () | i -> i)
    | _ -> itself ()
  in
  let find ((_, path), c) = Path.position (Path.parse path) ~missing:(if holds_missing c then Path.alone else Path.nowhere) ~at_end:(at_end c) in
  let asked = function Field (_, Not _) -> None | Field (path, c) -> Some ((turn c, path), c) | _ -> None in
  let conditions = List.filter_map asked (match simplify t.node with And l -> l | node -> [ node ]) in
  let finds = List.map find (List.stable_sort (fun (a, _) (b, _) -> Stdlib.compare b a) (List.rev conditions)) in
  fun doc -> List.find_map (fun find -> match find doc with i when i >= 0 -> Some i | _ -> None) finds
