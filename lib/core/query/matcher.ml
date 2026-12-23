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
  | Place of (Bson.t -> bool)
  | Never

and inner = Itself of condition list | Within of node

and node =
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

(* the whole number that $mod sees *)
let truncated (v : Bson.t) =
  match v with
  | Float f -> Num.to_int64 (Float (Float.trunc f))
  | Decimal128 _ -> Decimal.to_int64 (Decimal.round `Down ~places:0 (Bson.decimal v))
  | v -> Num.to_int64 v

(* what bit a value has at a position, if it has bits; a number goes on with its sign *)
let bit (v : Bson.t) : (int -> bool) option =
  match v with
  | Binary { subtype; data } ->
    let data = Bson.payload ~subtype data in
    Some (fun p -> p / 8 < String.length data && Char.code data.[p / 8] lsr (p land 7) land 1 = 1)
  | v -> Option.map (fun n p -> Int64.logand (Int64.shift_right n (min p 63)) 1L = 1L) (Num.to_int64 v)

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
  | Place test -> test v
  | Never -> false

and holds conditions v = List.for_all (fun c -> holds_one c v) conditions

(* a missing field is null to a comparison *)
let holds_missing = function (Eq _ | Lt _ | Lte _ | Gt _ | Gte _ | In _) as c -> holds_one c Null | _ -> false
let opens = function Exists | Size _ | Element _ | Place _ -> false | _ -> true

(* ---- reading a selector --------------------------------------------------------- *)

(* [{$ref: "users", $id: 5}] names another document and is a value. Where a selector could stand just as well, one of its
   fields is enough. *)
let is_operators ?(partly = false) : Bson.t -> bool = function
  | Document ((k, _) :: _ as d) ->
    let has k = List.mem_assoc k d in
    Bson.is_operator_key k && not (if partly then has "$ref" || has "$id" || has "$db" else has "$ref" && has "$id")
  | _ -> false

let small name v =
  match Schema.natural ~code:2 name v with
  | n when n <= 0x7fffffffL -> Int64.to_int n
  | n -> refuse 2 "%s: %Ld is too large" name n

let bits name (v : Bson.t) =
  let set n = match bit v with Some bit -> List.filter bit (List.init n Fun.id) | None -> [] in
  match v with
  | Array l -> List.map (small "a bit position") l
  | Binary { subtype; data } -> set (8 * String.length (Bson.payload ~subtype data))
  | v when Num.is_number v -> ignore (Schema.natural name v); set 63
  | _ -> refuse 2 "%s takes an Array, a number, or a BinData" name

(* [$regex] and [$options] are one condition, in whatever order they come *)
let regex all =
  let pattern, options =
    List.fold_left
      (fun (pattern, options) (name, (v : Bson.t)) ->
        match (name, v) with
        | "$regex", String p -> (Some p, options)
        | "$regex", Regex { pattern; options = "" } -> (Some pattern, options)
        | "$regex", Regex { pattern; options = own } -> if options = "" then (Some pattern, own) else refuse 51074 "options set in both $regex and $options"
        | "$regex", _ -> refuse 2 "$regex has to be a string"
        | "$options", String o -> if options = "" then (pattern, o) else refuse 51075 "options set in both $regex and $options"
        | "$options", _ -> refuse 2 "$options has to be a string"
        | _ -> (pattern, options))
      (None, "") all
  in
  match pattern with Some p -> Schema.pattern ~options p | None -> refuse 2 "$options needs a $regex"

let in_ (v : Bson.t) =
  match v with
  | Array l ->
    let values, patterns =
      List.partition_map
        (fun (v : Bson.t) ->
          match v with
          | Regex { pattern; options } -> Right (Pattern.compile ~options pattern)
          | v when is_operators v -> refuse 2 "cannot nest $ under $in"
          | v -> Left v)
        l
    in
    In (Array.of_list (List.sort_uniq Bson.compare values), patterns)
  | _ -> refuse 2 "$in needs an array"

let mod_ (v : Bson.t) =
  match v with
  | Array [ d; r ] when Num.is_number d && Num.is_number r -> (
    match (truncated d, truncated r) with
    | Some 0L, _ -> refuse 2 "divisor cannot be 0"
    | Some divisor, Some remainder -> Mod { divisor; remainder }
    | _ -> refuse 2 "malformed mod, divisor and remainder have to fit in 64 bits")
  | _ -> refuse 2 "malformed mod, needs to be an array of two numbers, the divisor and the remainder"

(* what asks something of a field, and what of a whole document *)
let of_field =
  [ "$eq"; "$ne"; "$gt"; "$gte"; "$lt"; "$lte"; "$in"; "$nin"; "$exists"; "$type"; "$size"; "$all"; "$elemMatch"; "$mod"; "$regex"; "$options";
    "$bitsAllSet"; "$bitsAnySet"; "$bitsAllClear"; "$bitsAnyClear"; "$geoWithin"; "$within"; "$geoIntersects"; "$near"; "$nearSphere"; "$geoNear" ]

let of_document = [ "$and"; "$or"; "$nor"; "$expr"; "$jsonSchema"; "$comment"; "$where"; "$text"; "$sampleRate"; "$alwaysTrue"; "$alwaysFalse" ]

let rec condition (v : Bson.t) =
  match v with
  | Document operators when is_operators v -> List.concat_map (operator operators) operators
  | Regex { pattern; options } -> [ Regex (Pattern.compile ~options pattern) ]
  | v -> [ Eq v ]

and operator all (name, (v : Bson.t)) =
  let bound make = match v with Regex _ -> refuse 2 "Can't have RegEx as arg to %s" name | v -> [ make v ] in
  match name with
  | "$eq" -> [ Eq v ]
  | "$ne" -> bound (fun v -> Not [ Eq v ])
  | "$gt" -> bound (fun v -> Gt v)
  | "$gte" -> bound (fun v -> Gte v)
  | "$lt" -> bound (fun v -> Lt v)
  | "$lte" -> bound (fun v -> Lte v)
  | "$in" -> [ in_ v ]
  | "$nin" -> [ Not [ in_ v ] ]
  | "$exists" -> if Expr.truthy v then [ Exists ] else [ Not [ Exists ] ]
  | "$not" -> (
    match v with
    | Regex _ -> [ Not (condition v) ]
    | Document (_ :: _ as operators) -> [ Not (List.concat_map (operator operators) operators) ]
    | _ -> refuse 2 "$not needs a regex or a document of operators")
  | "$regex" -> [ Regex (regex all) ]
  | "$options" -> if List.mem_assoc "$regex" all then [] else refuse 2 "$options needs a $regex"
  | "$type" -> [ Type (Schema.type_codes v) ]
  | "$mod" -> [ mod_ v ]
  | "$size" -> [ Size (small name v) ]
  | "$all" -> (
    match v with
    | Array [] -> [ Never ]
    | Array (Document (("$elemMatch", _) :: _) :: _ as l) ->
      List.concat_map
        (function Bson.Document ((("$elemMatch", _) as o) :: _) -> operator [] o | _ -> refuse 2 "$all has $elemMatch everywhere or nowhere")
        l
    | Array l ->
      List.concat_map
        (function
          | Bson.Document ((k, _) :: _) when List.mem k of_field -> refuse 2 "no $ expressions in $all"
          | Regex _ as v -> condition v
          | v -> [ Eq v ])
        l
    | _ -> refuse 2 "$all needs an array")
  | "$elemMatch" -> (
    match v with
    | Document _ -> let inner = inner v in [ Element { inner; test = inside inner } ]
    | _ -> refuse 2 "$elemMatch needs an Object")
  | "$bitsAllSet" -> [ Bits { set = true; all = true; at = bits name v } ]
  | "$bitsAnySet" -> [ Bits { set = true; all = false; at = bits name v } ]
  | "$bitsAllClear" -> [ Bits { set = false; all = true; at = bits name v } ]
  | "$bitsAnyClear" -> [ Bits { set = false; all = false; at = bits name v } ]
  | "$geoWithin" | "$within" -> [ Place (Geo.within v) ]
  | "$geoIntersects" -> [ Place (Geo.intersects v) ]
  | "$near" | "$nearSphere" -> [ Place (Geo.near (Geo.centre ~all (name, v))) ]
  | "$maxDistance" | "$minDistance" when List.mem_assoc "$near" all || List.mem_assoc "$nearSphere" all -> []
  | _ -> refuse 2 "unknown operator: %s" name

and inner (v : Bson.t) =
  let of_whole = match v with Document ((k, _) :: _) -> List.mem k of_document | _ -> false in
  if is_operators ~partly:true v && not of_whole then Itself (condition v) else Within (read ~nested:true v)

and inside = function
  | Itself conditions -> holds conditions
  | Within node -> (
    let test = run node in
    function
    | Document _ as v -> test v
    (* its fields are 0, 1, 2 *)
    | Array l -> test (Document (List.mapi (fun i v -> (string_of_int i, v)) l))
    | _ -> false)

and read ?(nested = false) ?vars (selector : Bson.t) =
  match selector with
  | Document [ one ] -> clause ~nested ?vars one
  | Document clauses -> And (List.map (clause ~nested ?vars) clauses)
  | _ -> refuse 14 "Expected field filter to be of type object"

and clause ~nested ?vars (name, (v : Bson.t)) =
  let list () =
    match v with
    | Array (_ :: _ as l) ->
      List.map (function Bson.Document _ as s -> read ~nested ?vars s | _ -> refuse 2 "%s argument's entries must be objects" name) l
    | _ -> refuse 2 "%s argument must be a non-empty array" name
  in
  let field () = match condition v with [ c ] -> Field (name, c) | cs -> And (List.map (fun c -> Field (name, c)) cs) in
  match name with
  | "$and" -> And (list ())
  | "$or" -> Or (list ())
  | "$nor" -> Nor (list ())
  | "$expr" | "$where" | "$text" | "$sampleRate" when nested -> refuse 2 "%s can only be applied to the top-level document" name
  | "$expr" ->
    let e = Expr.compile ?vars v in
    Doc (fun doc -> Expr.truthy (Expr.run e doc))
  | "$jsonSchema" -> Doc (Schema.compile v)
  | "$comment" -> And []
  | "$alwaysTrue" | "$alwaysFalse" ->
    if Schema.natural name v <> 1L then refuse 9 "%s must be an integer value of 1" name;
    if name = "$alwaysTrue" then And [] else Or []
  | "$sampleRate" -> (
    match Bson.as_float v with
    | Some rate when rate >= 0. && rate <= 1. -> Doc (fun _ -> Id.random () < rate)
    | _ -> refuse 2 "$sampleRate needs a number from 0 to 1")
  | "$where" -> refuse 2 "$where runs JavaScript, which is not supported; $expr does most of what it is for"
  | "$text" -> refuse 27 "text index required for $text query"
  | "$ref" | "$id" | "$db" -> Field (name, Eq v)
  | _ when Bson.is_operator_key name -> refuse 2 "unknown top level operator: %s" name
  | _ -> field ()

(* paths are parsed once: a node with its paths *)
and prepare = function
  | Field (name, c) -> (
    match c with
    | Not cs -> `Not (List.map (fun c -> prepare (Field (name, c))) cs)
    | c -> `Field (Path.parse name, opens c, holds_missing c, holds_one c, c))
  | And l -> `And (List.map prepare l)
  | Or l -> `Or (List.map prepare l)
  | Nor l -> `Nor (List.map prepare l)
  | Doc test -> `Doc test

and eval node doc =
  match node with
  | `Field (path, open_last, missing, test, _) -> Path.exists path ~open_last ~missing test doc
  | `And l -> eval_all l doc
  | `Or l -> eval_any l doc
  | `Not l -> not (eval_all l doc)
  | `Nor l -> not (eval_any l doc)
  | `Doc test -> test doc

and eval_all l doc = match l with [] -> true | n :: rest -> eval n doc && eval_all rest doc
and eval_any l doc = match l with [] -> false | n :: rest -> eval n doc || eval_any rest doc

and run node = eval (prepare node)

type prepared =
  [ `Field of Path.t * bool * bool * (Bson.t -> bool) * condition
  | `And of prepared list
  | `Or of prepared list
  | `Not of prepared list
  | `Nor of prepared list
  | `Doc of Bson.t -> bool ]

type t = { node : node; prepared : prepared; selector : Bson.t }

let compile ?vars selector =
  let node = read ?vars selector in
  { node; prepared = prepare node; selector }

let matches t doc = eval t.prepared doc
let node t = t.node
let source t = t.selector
let element v = inside (inner v)
let all = compile (Document [])
let is_all t = match t.node with And [] -> true | _ -> false
let schema = Schema.compile

let fields t =
  let exception Whole in
  let rec go acc = function
    | Field (name, _) ->
      let top = Path.top name in
      if List.mem top acc then acc else top :: acc
    | And l | Or l | Nor l -> List.fold_left go acc l
    | Doc _ -> raise Whole
  in
  match go [] t.node with names -> Some names | exception Whole -> None

let position t doc =
  let rec go = function
    | `Field (path, _, _, _, Element { test; _ }) -> Path.position path ~open_last:true ~missing:false test doc
    | `Field (path, open_last, missing, test, _) -> Path.position path ~open_last ~missing test doc
    | `And l -> List.fold_left (fun found n -> match go n with -1 -> found | i -> i) (-1) l
    | `Or l -> ( match List.find_opt (fun n -> eval n doc) l with Some n -> go n | None -> -1)
    | `Not _ | `Nor _ | `Doc _ -> -1
  in
  match go t.prepared with -1 -> None | i -> Some i

let nearest t =
  let near = function
    | path, (Bson.Document all as v) when is_operators v ->
      List.find_opt (fun (k, _) -> k = "$near" || k = "$nearSphere") all
      |> Option.map (fun o ->
             let centre = Geo.centre ~all o in
             fun doc -> match Path.get doc path with Some v -> Geo.distance centre v | None -> Float.infinity)
    | _ -> None
  in
  List.find_map near (Bson.fields t.selector)
