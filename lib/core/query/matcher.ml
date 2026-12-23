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
  | Collated of { by : Collation.t; condition : condition; keys : condition }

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
  | Text of Text_index.asked
  | Doc of { reads : string list option; holds : Bson.t -> bool }

(* ---- a value against a condition: what the condition alone says is found out once ----------- *)

(* A range holds values of its own type only, unless it is bounded by the ends of the order, and no NaN but the one it begins or
   ends with. *)
let range (bound : Bson.t) fits : Bson.t -> bool =
  match bound with
  | Min_key | Max_key -> fun v -> fits (Bson.compare v bound)
  | _ ->
    let rank = Bson.type_rank bound and to_nan = Num.is_nan bound in
    fun v -> Bson.type_rank v = rank && match Bson.compare v bound with 0 -> fits 0 | c -> fits c && not (to_nan || Num.is_nan v)

(* whether it is among values that are sorted, from [lo] and before [hi] *)
let rec among values lo hi v =
  lo < hi
  &&
  let mid = (lo + hi) / 2 in
  match Bson.compare v (Array.unsafe_get values mid) with 0 -> true | c -> if c < 0 then among values lo mid v else among values (mid + 1) hi v

(* the whole number that $mod sees *)
let truncated (v : Bson.t) =
  match v with
  | Float f -> Num.to_int64 (Float (Float.trunc f))
  | Decimal128 _ -> Decimal.to_int64 (Bson.decimal v)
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

let rec meets : condition -> Bson.t -> bool = function
  | Eq x -> fun v -> Bson.equal x v
  | Lt x -> range x (fun c -> c < 0)
  | Lte x -> range x (fun c -> c <= 0)
  | Gt x -> range x (fun c -> c > 0)
  | Gte x -> range x (fun c -> c >= 0)
  | In (values, []) -> fun v -> among values 0 (Array.length values) v
  | In (values, patterns) -> fun v -> among values 0 (Array.length values) v || List.exists (fun p -> matches_pattern p v) patterns
  | Regex p -> fun v -> matches_pattern p v
  | Exists -> fun _ -> true
  | Type codes -> fun v -> List.memq (Schema.type_code v) codes
  | Size n -> ( function Array l -> List.compare_length_with l n = 0 | _ -> false)
  | Mod { divisor; remainder } -> fun v -> ( match truncated v with Some n -> Int64.rem n divisor = remainder | None -> false)
  | Bits { set; all; at } -> (
    fun v ->
      match bit v with
      | Some bit -> if all then List.for_all (fun p -> bit p = set) at else List.exists (fun p -> bit p = set) at
      | None -> false)
  | Not conditions -> let test = holds conditions in fun v -> not (test v)
  | Element { test; _ } -> ( function Array l -> List.exists test l | _ -> false)
  | Place p -> p.holds
  | Near _ | Never -> fun _ -> false
  | Collated { by; keys = In (values, (_ :: _ as patterns)); _ } ->
    let test = seen by (In (values, [])) in
    fun v -> test v || List.exists (fun p -> matches_pattern p v) patterns
  | Collated { by; keys; _ } -> seen by keys

(* Only a value of the same kind as the constant can have a text that matters. *)
and seen by keys =
  let test = meets keys and is_deep = function Bson.Array _ | Document _ -> true | _ -> false in
  let deep = match keys with Eq v | Lt v | Lte v | Gt v | Gte v -> is_deep v | In (values, _) -> Array.exists is_deep values | _ -> false in
  function
  | (String _ | Symbol _) as v -> test (Collation.value (Some by) v)
  | (Array _ | Document _) as v when deep -> test (Collation.value (Some by) v)
  | v -> test v

and holds conditions = Schema.all (List.map meets conditions)

(* a missing field is null to a comparison *)
let holds_missing = function (Eq _ | Lt _ | Lte _ | Gt _ | Gte _ | In _ | Collated _) as c -> meets c Null | _ -> false
let opens = function Exists | Size _ | Element _ | Place _ | Near _ -> false | _ -> true

(* ---- texts in the order of a collation ------------------------------------------- *)

let equal v = Eq v

let compared collation make v =
  match collation with
  | Some by when Collation.has_text v -> Collated { by; condition = make v; keys = make (Collation.value collation v) }
  | _ -> make v

(* Of several that the collation takes for the same the first one is there. *)
let one_of collation values patterns =
  match collation with
  | Some by when List.exists Collation.has_text values ->
    let keyed = List.stable_sort (fun (a, _) (b, _) -> Bson.compare a b) (List.map (fun v -> (Collation.value collation v, v)) values) in
    let add all (key, v) = match all with (last, _) :: _ when Bson.equal last key -> all | _ -> (key, v) :: all in
    let keys, values = List.split (List.rev (List.fold_left add [] keyed)) in
    Collated { by; condition = In (Array.of_list values, patterns); keys = In (Array.of_list keys, patterns) }
  | _ -> In (Array.of_list (List.sort_uniq Bson.compare values), patterns)

(* as it was written, and by what it compares *)
let written = function Collated { by; condition; _ } -> (condition, Some by) | c -> (c, None)

(* Values with the sort keys of a collation in the place of their texts are asked with those of the same one, and else for nothing that is
   about texts. *)
let of_keys collation c =
  match c with
  | Collated { keys = In (_, _ :: _); _ } -> None
  | Collated { by; keys; _ } -> if Collation.same collation (Some by) then Some keys else None
  | _ when Option.is_none collation -> Some c
  | Regex _ | In (_, _ :: _) -> None
  | Eq v | Lt v | Lte v | Gt v | Gte v when Collation.has_text v -> None
  | In (values, _) when Array.exists Collation.has_text values -> None
  | c -> Some c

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
    | None, Collated { by; condition = In ([| v |], []); _ } -> Field (path, compared (Some by) equal v)
    | None, In ([||], [ p ]) -> Field (path, Regex p)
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
    (* only of single values: an [$in] that is there already stays a condition of its own *)
    | Field (path, _) :: _ as l when List.for_all (function Field (p, (Eq _ | Regex _ | Collated { condition = Eq _; _ })) -> String.equal p path | _ -> false) l ->
      let conditions = List.filter_map (function Field (_, c) -> Some (written c) | _ -> None) l in
      let values = List.filter_map (function Eq v, _ -> Some v | _ -> None) conditions in
      let patterns = List.filter_map (function Regex p, _ -> Some p | _ -> None) conditions in
      simplify (Field (path, one_of (List.find_map snd conditions) values patterns))
    | l -> if List.exists (function And [] -> true | _ -> false) l then And [] else Or l)
  | Nor l -> ( match simplify (Or l) with And [] -> Or [] | Or [] -> And [] | _ -> node)
  | Text _ | Doc _ -> node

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

let rec texts = function Text asked -> [ asked ] | And l | Or l -> List.concat_map texts l | Field _ | Nor _ | Doc _ -> []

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

let in_ collation (v : Bson.t) =
  match v with
  | Array l ->
    let values, patterns =
      List.partition_map
        (fun (v : Bson.t) ->
          match v with
          | Regex { pattern; options } -> Right (Pace.now (); Pattern.compile ~options pattern)
          | v when is_operators v -> refuse 2 "cannot nest $ under $in"
          | v -> Left v)
        l
    in
    one_of collation values patterns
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

let is_condition : Bson.t -> bool = function
  | Regex _ -> true
  | Document ((k, _) :: _) -> Bson.is_operator_key k && List.exists (String.equal k) of_field
  | _ -> false

let of_document = [ "$and"; "$or"; "$nor"; "$expr"; "$jsonSchema"; "$comment"; "$where"; "$text"; "$sampleRate"; "$alwaysTrue"; "$alwaysFalse" ]

let many = 100

let rec condition (vars : Vars.t) (v : Bson.t) =
  match v with
  | Document (((("$near" | "$nearSphere") as name), v) :: all) ->
    let known name = name = "$minDistance" || name = "$maxDistance" in
    List.iter (fun (name, _) -> if not (known name) then refuse 34413 "invalid argument in geo near query: %s" name) all;
    [ Near (Geo.centre ~all (name, v)) ]
  | Document operators when is_operators v -> List.concat_map (operator vars operators) operators
  | Regex { pattern; options } -> Pace.now (); [ Regex (Pattern.compile ~options pattern) ]
  | v -> [ compared vars.collation equal v ]

and operator vars all (name, (v : Bson.t)) =
  let bound make = match v with Regex _ -> refuse 2 "Can't have RegEx as arg to %s" name | v -> [ compared vars.collation make v ] in
  match name with
  | "$eq" -> [ compared vars.collation equal v ]
  | "$ne" -> [ Not (bound equal) ]
  | "$gt" -> bound (fun v -> Gt v)
  | "$gte" -> bound (fun v -> Gte v)
  | "$lt" -> bound (fun v -> Lt v)
  | "$lte" -> bound (fun v -> Lte v)
  | "$in" -> [ in_ vars.collation v ]
  | "$nin" -> [ Not [ in_ vars.collation v ] ]
  | "$exists" -> if Expr.truthy v then [ Exists ] else [ Not [ Exists ] ]
  | "$not" -> (
    match v with
    | Regex _ -> [ Not (condition vars v) ]
    | Document ((("$near" | "$nearSphere"), _) :: _) -> misplaced ()
    | Document (_ :: _ as operators) -> [ Not (List.concat_map (operator vars operators) operators) ]
    | Document [] -> refuse 2 "$not argument must be a non-empty object"
    | _ -> refuse 2 "$not argument must be a regex or an object")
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
        (function Bson.Document ((("$elemMatch", _) as o) :: _) -> operator vars [] o | _ -> refuse 2 "$all has $elemMatch everywhere or nowhere")
        l
    | Array l ->
      List.concat_map
        (function
          | Bson.Document ((k, _) :: _) when List.mem k of_field -> refuse 2 "no $ expressions in $all"
          | Regex _ as v -> condition vars v
          | v -> [ compared vars.collation equal v ])
        l
    | _ -> refuse 2 "$all needs an array")
  | "$elemMatch" -> (
    match v with
    | Document _ -> let inner = inner vars v in [ Element { inner; test = inside inner } ]
    | _ -> refuse 2 "$elemMatch needs an Object")
  | "$bitsAllSet" -> [ Bits { set = true; all = true; at = bits name v } ]
  | "$bitsAnySet" -> [ Bits { set = true; all = false; at = bits name v } ]
  | "$bitsAllClear" -> [ Bits { set = false; all = true; at = bits name v } ]
  | "$bitsAnyClear" -> [ Bits { set = false; all = false; at = bits name v } ]
  | ("$geoWithin" | "$within" | "$geoIntersects") when List.compare_length_with all 1 > 0 -> refuse 2 "%s stands alone in the conditions of a field" name
  | "$geoWithin" | "$within" -> [ Place (Geo.within name v) ]
  | "$geoIntersects" -> [ Place (Geo.intersects v) ]
  | "$near" | "$nearSphere" -> refuse 2 "%s must come first in the conditions of a field" name
  | _ -> refuse 2 "unknown operator: %s" name

and inner vars (v : Bson.t) =
  let of_whole = match v with Document ((k, _) :: _) -> List.mem k of_document | _ -> false in
  if is_operators ~partly:true v && not of_whole then match condition vars v with [ Near _ ] -> misplaced () | conditions -> Itself conditions
  else
    match read ~nested:true vars v with
    | node when has_near node -> misplaced ()
    | node when simplify node = Or [] -> Itself [ Never ]
    | node -> Within (prepare node)

and inside = function
  | Itself conditions -> holds conditions
  | Within test -> (
    function
    | Document _ as v -> passes test v
    (* its fields are 0, 1, 2 *)
    | Array l -> passes test (Document (List.mapi (fun i v -> (string_of_int i, v)) l))
    | _ -> false)

and read ~nested vars (selector : Bson.t) =
  match selector with
  | Document [ one ] -> clause ~nested vars one
  | Document clauses -> And (List.map (clause ~nested vars) clauses)
  | _ -> refuse 14 "Expected field filter to be of type object"

and clause ~nested vars (name, (v : Bson.t)) =
  let list () =
    match v with
    | Array (_ :: _ as l) ->
      List.map (function Bson.Document _ as s -> read ~nested vars s | _ -> refuse 2 "%s argument's entries must be objects" name) l
    | Array [] -> refuse 2 "%s argument must be a non-empty array" name
    | _ -> refuse 2 "%s argument must be an array" name
  in
  let field () =
    if Path.is_longer name ~than:180 then refuse 5729100 "FieldPath is too long";
    match condition vars v with [ c ] -> Field (name, c) | cs -> And (List.map (fun c -> Field (name, c)) cs)
  in
  match name with
  | "$and" -> And (list ())
  | "$or" -> Or (list ())
  | "$nor" -> let l = list () in if List.exists (fun node -> texts node <> []) l then refuse 2 "text expression not allowed in nor" else Nor l
  | "$expr" | "$where" | "$text" | "$sampleRate" when nested -> refuse 2 "%s can only be applied to the top-level document" name
  | "$expr" ->
    (* it may ask for a score, but gets none *)
    let e = Expr.compile ~vars:{ vars with scored = true } v in
    Doc { reads = Expr.paths v; holds = (fun doc -> Expr.truthy (Expr.run e doc)) }
  | "$jsonSchema" -> Doc { reads = None; holds = Json_schema.compile v }
  | "$comment" -> And []
  | "$alwaysTrue" | "$alwaysFalse" ->
    if Schema.natural name v <> 1L then refuse 9 "%s must be an integer value of 1" name;
    if name = "$alwaysTrue" then And [] else Or []
  | "$sampleRate" -> (
    match Bson.as_float v with
    | Some rate when rate >= 0. && rate <= 1. -> Doc { reads = Some []; holds = (fun _ -> Id.random () < rate) }
    | _ -> refuse 2 "$sampleRate needs a number from 0 to 1")
  | "$where" -> refuse 2 "$where runs JavaScript, which is not supported; $expr does most of what it is for"
  | "$text" -> Text (Text_index.asked v)
  | "$ref" | "$id" | "$db" -> Field (name, compared vars.collation equal v)
  | _ when Bson.is_operator_key name ->
    refuse 2 "unknown top level operator: %s. If you have a field name that starts with a '$' symbol, consider using $getField or $setField." name
  | _ -> field ()

(* Where there are many of them others go on in between: each may have to go through all of a large document. *)
and prepare_all answer l =
  let tests = List.map prepare l in
  if List.compare_length_with tests many < 0 then tests
  else
    let make_room = Whole (fun _ -> Pace.now (); answer) in
    List.concat_map Fun.id (List.mapi (fun i test -> if i land 15 = 15 then [ make_room; test ] else [ test ]) tests)

(* everything about a condition and its path is found out once *)
and prepare = function
  | Field (name, Not conditions) -> Not_all (prepare_all true (List.map (fun c -> Field (name, c)) conditions))
  | Field (name, Near centre) -> let path = Path.parse name in Whole (fun doc -> Geo.is_in_range centre (fst (Geo.nearest centre path doc)))
  | Field (name, condition) ->
    At { path = Path.parse name; opens = opens condition; missing = holds_missing condition; holds = meets condition; condition }
  | And l -> All (prepare_all true l)
  | Or l as node -> (
    (* many values of one field are found faster as an [$in] *)
    match if Wide.few l then node else simplify node with Field _ as one -> prepare one | _ -> Any (prepare_all false l))
  | Nor l -> None_of (prepare_all false l)
  | Text _ -> Whole (fun _ -> refuse 27 "text index required for $text query")
  | Doc { holds; _ } -> Whole holds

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

type t = { node : node; test : test; selector : Bson.t; near : near option; text : text option }
and near = { field : string; centre : Geo.centre; others : t }
and text = { asked : Text_index.asked; beside : node list; around : node list option }

let of_nodes selector nodes = { node = And nodes; test = prepare (And nodes); selector; near = None; text = None }

let near_of selector node =
  let conjuncts = match simplify node with And l -> l | node -> [ node ] in
  let near, others = List.partition_map (function Field (name, Near centre) -> Left (name, centre) | n -> if has_near n then misplaced () else Right n) conjuncts in
  match near with
  | [ (field, centre) ] -> Some { field; centre; others = of_nodes selector others }
  | _ -> refuse 2 "Too many geoNear expressions"

(* the [$text], and what stands around it *)
let rec text_in = function
  | Text asked -> Some { asked; beside = []; around = None }
  | And l -> with_others l (fun others text -> match text.around with None -> { text with beside = others @ text.beside } | Some l -> { text with around = Some (others @ l) })
  | Or l -> with_others l (fun _ text -> { text with around = Some (Option.value ~default:[] text.around) })
  | Field _ | Nor _ | Doc _ -> None

and with_others l f = List.find_map (fun node -> Option.map (f (List.filter (( != ) node) l)) (text_in node)) l

let with_text t node =
  let rec put = function Text _ -> node | And l -> And (List.map put l) | Or l -> Or (List.map put l) | other -> other in
  let node = put t.node in
  { t with node; test = prepare node; text = None }

let compile ?(vars = Vars.none) selector =
  Limits.check_asked selector;
  let node = read ~nested:false vars selector in
  let t = { node; test = prepare node; selector; near = (if has_near node then near_of selector node else None); text = None } in
  match texts node with
  | [] -> t
  | _ when has_near node -> refuse 2 "text and geoNear not allowed in same query"
  | _ :: _ :: _ -> refuse 2 "Too many text expressions"
  (* beside an [{}] in an [$or] it does not matter *)
  | [ _ ] -> ( match text_in (simplify node) with None -> with_text t (Or []) | text -> { t with text })

(* what an [$elemMatch] asks is not looked for *)
let vouched names t =
  let rec go = function
    | At ({ path; condition = Place p; _ } as at) when List.mem (Path.to_string path) names -> At { at with condition = Place { p with vouched = true } }
    | All l -> All (List.map go l)
    | Any l -> Any (List.map go l)
    | Not_all l -> Not_all (List.map go l)
    | None_of l -> None_of (List.map go l)
    | test -> test
  in
  if names = [] then t else { t with test = go t.test }

let matches t doc = passes t.test doc
let node t = t.node
let simplified t = simplify t.node

let values ?collation c =
  match of_keys collation c with Some (Eq v) -> Some [ v ] | Some (In (values, [])) -> Some (Array.to_list values) | _ -> None

let id ?collation t =
  match simplified t with
  | Field ("_id", c) -> ( match of_keys collation c with Some (Eq (Null | Array _)) -> None | Some (Eq v) -> Some v | _ -> None)
  | _ -> None

(* whether there are so many conditions that others have to go on in between *)
let is_long test =
  let exception Long in
  let rec count n = function
    | At _ | Whole _ -> if n >= many then raise_notrace Long else n + 1
    | All l | Any l | Not_all l | None_of l -> List.fold_left count n l
  in
  match count 0 test with _ -> false | exception Long -> true

let test t = if is_long t.test then Whole (passes t.test) else t.test
let rec missing = function Not l -> not (List.for_all missing l) | c -> holds_missing c
let source t = t.selector
let near t = t.near
let text t = t.text
let distance { field; centre; _ } = let path = Path.parse field in fun doc -> fst (Geo.nearest centre path doc)
let element ?collation v = inside (inner { Vars.none with collation } v)
let all = compile (Document [])
let is_all t = match t.node with And [] -> true | _ -> false
let both t other = let node = And [ t.node; other.node ] in { t with node; test = prepare node }

let paths t =
  let exception Whole in
  let rec go found = function
    | Field (_, (Never | Not [ Never ])) -> found
    | Field (name, Size _) -> Path.length_of name :: found
    | Field (name, _) -> name :: found
    | And l | Or l | Nor l -> List.fold_left go found l
    | Doc { reads = Some names; _ } -> List.rev_append names found
    | Text _ | Doc { reads = None; _ } -> raise Whole
  in
  match go [] t.node with names -> Some (List.sort_uniq String.compare names) | exception Whole -> None

let fields t = Option.map Path.tops (paths t)

let check_positional t =
  let rec check = function
    | Field _ | Doc { reads = Some []; _ } -> ()
    | And l | Or l | Nor l -> List.iter check l
    | Text _ -> refuse 2 "$text is not allowed in this context"
    | Doc _ -> refuse 224 "$expr and $jsonSchema are not allowed in this context"
  in
  check t.node

(* MongoDB asks the conditions of a selector in this order, and those of a kind by their path, however they are written. *)
let rec turn = function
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
  | Collated { condition; _ } -> turn condition

(* What is asked last tells the place. *)
let position t =
  let at_end c test =
    let itself v = if test v then Path.alone else Path.nowhere in
    fun ~opened (v : Bson.t) ->
      match (c, v) with
      | Element { test; _ }, Array l -> Path.first test l
      | Size _, _ -> itself v
      | _, Array l when opened -> ( match Path.first test l with i when i = Path.nowhere -> itself v | i -> i)
      | _ -> itself v
  in
  let find ((_, path), c) =
    let test = meets c and missing = holds_missing c in
    let holds path = Path.exists path ~open_last:(opens c) ~missing test in
    Path.position (Path.parse path) ~holds ~missing:(if missing then Path.alone else Path.nowhere) ~at_end:(at_end c test)
  in
  let asked = function Field (_, Not _) -> None | Field (path, c) -> Some ((turn c, path), c) | _ -> None in
  let conditions = List.filter_map asked (match simplify t.node with And l -> l | node -> [ node ]) in
  let finds = List.map find (List.stable_sort (fun (a, _) (b, _) -> Stdlib.compare b a) (List.rev conditions)) in
  fun doc -> List.find_map (fun find -> match find doc with i when i >= 0 -> Some i | _ -> None) finds
