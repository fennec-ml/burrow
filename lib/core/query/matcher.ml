open Refused
open Selector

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
  match pattern with Some p -> Schema.pattern (Vocabulary.pattern ~options) p | None -> refuse 2 "$options needs a $regex"

let in_ collation (v : Bson.t) =
  match v with
  | Array l ->
    let values, patterns =
      List.partition_map
        (fun (v : Bson.t) ->
          match v with
          | Regex { pattern; options } -> Right (Pace.now (); Vocabulary.pattern ~options pattern)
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
  | _ -> refuse 2 "malformed mod, needs a divisor and a remainder"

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
    [ Near (Vocabulary.centre ~all (name, v)) ]
  | Document operators when is_operators v -> List.concat_map (operator vars operators) operators
  | Regex { pattern; options } -> Pace.now (); [ Regex (Vocabulary.pattern ~options pattern) ]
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
  | "$geoWithin" | "$within" | "$geoIntersects" -> [ Place (Vocabulary.place name v) ]
  | "$near" | "$nearSphere" -> refuse 2 "%s must come first in the conditions of a field" name
  | "$where" -> refuse 2 "$where cannot be applied to a field"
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
  | "$where" when not vars.Vars.conditions -> refuse 2 "$where is not allowed in this context"
  | "$expr" | "$where" | "$text" | "$sampleRate" when nested -> refuse 2 "%s can only be applied to the top-level document" name
  (* it may ask for a score, but gets none *)
  | "$expr" -> Vocabulary.condition vars v
  | "$jsonSchema" -> Vocabulary.schema v
  | "$comment" -> And []
  | "$alwaysTrue" | "$alwaysFalse" ->
    if Schema.natural name v <> 1L then refuse 9 "%s must be an integer value of 1" name;
    if name = "$alwaysTrue" then And [] else Or []
  | "$sampleRate" -> (
    match Bson.as_float v with
    | Some rate when rate >= 0. && rate <= 1. -> whole ~reads:[] (fun _ -> Id.random () < rate)
    | _ -> refuse 2 "$sampleRate needs a number from 0 to 1")
  | "$where" -> Doc { reads = None; test = Runs (Script.condition (Option.get vars.scripts) v); known = None }
  | "$text" -> Text (Text_index.asked v)
  | "$ref" | "$id" | "$db" -> Field (name, compared vars.collation equal v)
  | _ when Bson.is_operator_key name ->
    refuse 2 "unknown top level operator: %s. If you have a field name that starts with a '$' symbol, consider using $getField or $setField." name
  | _ -> field ()

(* An [$and] in an [$and] is no level of its own, or what is computed there is asked for before the conditions that come after it. *)
and conjuncts = function And l -> List.concat_map conjuncts l | node -> [ node ]
and disjuncts = function Or l -> List.concat_map disjuncts l | node -> [ node ]

(* Where there are many of them others go on in between: each may have to go through all of a large document. *)
and prepare_all answer l =
  let last, first = List.partition computes (List.map prepare l) in
  let tests = first @ last in
  if List.compare_length_with tests many < 0 then tests
  else
    let make_room = Whole (fun _ -> Pace.now (); answer) in
    List.concat_map Fun.id (List.mapi (fun i test -> if i land 15 = 15 then [ make_room; test ] else [ test ]) tests)

(* everything about a condition and its path is found out once *)
and prepare = function
  | Field (name, Not conditions) -> Not_all (prepare_all true (List.map (fun c -> Field (name, c)) conditions))
  | Field (name, Near centre) -> let path = Path.parse name in Whole (fun doc -> Geo.is_in_range centre (fst (Vocabulary.nearest centre path doc)))
  | Field (name, condition) ->
    At { path = Path.parse name; opens = opens condition; missing = missing condition; holds = meets condition; condition }
  | And _ as node -> All (prepare_all true (conjuncts node))
  | Or l as node -> (
    (* many values of one field are found faster as an [$in] *)
    match if Wide.few l then node else simplify node with Field _ as one -> prepare one | _ -> Any (prepare_all false (disjuncts node)))
  | Nor l -> None_of (prepare_all false (disjuncts (Or l)))
  | Text _ -> Whole (fun _ -> refuse 27 "text index required for $text query")
  | Doc { test; _ } -> test

and passes test doc =
  match test with
  | At { path; opens; missing; holds; _ } -> Path.exists path ~open_last:opens ~missing holds doc
  | All l -> passes_all l doc
  | Any l -> passes_any l doc
  | Not_all l -> not (passes_all l doc)
  | None_of l -> not (passes_any l doc)
  | Whole holds -> holds doc
  | Asks e | Value { expr = e; _ } -> Expr.truthy (Expr.run e doc)
  | Runs script -> script.holds doc

and passes_all l doc = match l with [] -> true | t :: rest -> passes t doc && passes_all rest doc
and passes_any l doc = match l with [] -> false | t :: rest -> passes t doc || passes_any rest doc

type t = {
  node : node;
  simple : node;
  test : test;
  selector : Bson.t;
  vars : Vars.t;
  near : near option;
  text : text option;
  has_text : bool;
}

and near = { field : string; centre : Geo.centre; others : t }
and text = { asked : Text_index.asked; beside : node list; around : node list option }

let of_node vars selector node = { node; simple = simplify node; test = prepare node; selector; vars; near = None; text = None; has_text = false }
let of_nodes t nodes = of_node t.vars t.selector (And nodes)
let with_node t node = { (of_node t.vars t.selector node) with near = t.near; text = t.text; has_text = t.has_text }

let near_of vars selector node =
  (* where no document can match, it is still said from where they are to come *)
  let all = match simplify node with Or [] -> conjuncts node | And l -> l | node -> [ node ] in
  let near, others = List.partition_map (function Field (name, Near centre) -> Left (name, centre) | n -> if has_near n then misplaced () else Right n) all in
  match near with
  | [ (field, centre) ] -> Some { field; centre; others = of_node vars selector (And others) }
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
  { (with_node t (put t.node)) with text = None; has_text = false }

let plain ?(vars = Vars.none) selector =
  Limits.check_asked selector;
  let node = read ~nested:false vars selector in
  let near = if has_near node then near_of vars selector node else None in
  let t = { (of_node vars selector node) with near } in
  match texts node with
  | [] -> t
  | _ when has_near node -> refuse 2 "text and geoNear not allowed in same query"
  | _ :: _ :: _ -> refuse 2 "Too many text expressions"
  (* beside an [{}] in an [$or] it does not matter, nor beside what no document can meet *)
  | [ _ ] -> { (match text_in t.simple with None -> with_text t (Or []) | text -> { t with text }) with has_text = true }

let compile ?vars selector = Vocabulary.whole (); plain ?vars selector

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

let%fixture name k = Printf.sprintf "f%d" k
let%fixture numbers n f = List.init n (fun k -> (name k, f k))

(* a few and many, on both sides of where a table is made *)
let%fixture sizes = [ 1; 15; 16; 17; 40; 600 ]

let%fixture each f = List.iter (fun n -> f n (Printf.sprintf " (%d)" n)) sizes

let%test_unit "a schema" =
  let holds schema doc = matches (compile (Bson.doc [ ("$jsonSchema", Bson.doc schema) ])) (Bson.doc doc) in
  let names n = Bson.array (List.init n (fun k -> Bson.str (name k))) and number = Bson.doc [ ("bsonType", Bson.str "int") ] in
  each (fun n what ->
      let whole = numbers n Bson.int and short = numbers (n - 1) Bson.int and text = (name (n - 1), Bson.str "x") in
      let is said expected schema doc = Hunt_unit.check_eq (said ^ what) ~show:string_of_bool ~expected ~got:(holds schema doc) in
      is "all are there" true [ ("required", names n) ] (List.rev whole);
      is "one is not" false [ ("required", names n) ] short;
      is "one of a path is not" false [ ("required", Bson.array [ Bson.str "f0.a" ]) ] whole;
      let properties = ("properties", Bson.doc (numbers n (fun _ -> number))) in
      is "each as it should be" true [ properties ] whole;
      is "or not there" true [ properties ] short;
      is "one of them is not" false [ properties ] (short @ [ text ]);
      let no_others = [ properties; ("additionalProperties", Bool false) ] in
      is "no others" true no_others whole;
      is "but one" false no_others (whole @ [ ("_id", Bson.int 1) ]);
      let depends = [ ("dependencies", Bson.doc (numbers n (fun k -> Bson.array [ Bson.str (name ((k + 1) mod n)) ]))) ] in
      is "each needs the next" true depends whole;
      is "and the last the first" (n = 1) depends short;
      let one_of = [ ("properties", Bson.doc [ ("a", Bson.doc [ ("enum", Bson.array (List.init n (fun k -> Bson.doc [ ("x", Bson.int k); ("y", Bson.int 0) ]))) ]) ]) ] in
      is "one of these" true one_of [ ("a", Bson.doc [ ("y", Bson.int 0); ("x", Bson.int (n - 1)) ]) ];
      is "none of these" false one_of [ ("a", Bson.doc [ ("y", Bson.int 0); ("x", Bson.int n) ]) ])

let node t = t.node
let simplified t = t.simple

let id ?collation t =
  match simplified t with
  | Field ("_id", c) -> ( match of_entries collation c with Some (Eq (Null | Array _)) -> None | Some (Eq v) -> Some v | _ -> None)
  | _ -> None

(* whether there are so many conditions that others have to go on in between *)
let is_long test =
  let exception Long in
  let rec count n = function
    | At _ | Whole _ | Value _ | Asks _ | Runs _ -> if n >= many then raise_notrace Long else n + 1
    | All l | Any l | Not_all l | None_of l -> List.fold_left count n l
  in
  match count 0 test with _ -> false | exception Long -> true

let test t = if is_long t.test then Whole (passes t.test) else t.test
let source t = t.selector
let compiled_with t = t.vars
let collation t = t.vars.collation
let near t = t.near

let unordered t =
  match t.near with
  | None -> t
  | Some { field; centre; _ } -> { (with_node t (And [ Field (field, Place (Vocabulary.reach centre)); t.node ])) with near = None }

let refuse_order () =
  refuse 5626500
    "$geoNear, $near, and $nearSphere are not allowed in this context, as these operators require sorting geospatial data. If you do not need sort, consider \
     using $geoWithin instead."

let check_unordered t = if Option.is_some t.near then refuse_order ()
let has_text t = t.has_text
let text t = t.text
let distance { field; centre; _ } = let path = Path.parse field in fun doc -> fst (Vocabulary.nearest centre path doc)
let element ?collation v = let inner = inner { Vars.none with collation } v in (inner, inside inner)
let all = plain (Document [])
let is_all t = match t.node with And [] -> true | _ -> false
let both t other = with_node t (And [ t.node; other.node ])

let paths t =
  let exception Whole in
  let rec go found = function
    | Field (_, Never) -> found
    | Field (name, Not l) -> List.fold_left (fun found c -> go found (Field (name, c))) found l
    | Field (name, (Size _ | Exists)) -> Path.kind_of name :: found
    | Field (name, c) ->
      let top = Path.top name in
      (* nothing is there also where no document is on the way *)
      name :: (if String.equal top name || not (missing c) then found else Path.kind_of top :: found)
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
  | Place _ | Near _ | Not _ | Never | Beyond _ -> 17
  | Collated { condition; _ } -> turn condition

(* What is asked last tells the place, and so comes first here. *)
let telling t =
  let asked = function Field (_, Not _) -> None | Field (path, c) -> Some ((turn c, path), c) | _ -> None in
  let conditions = List.filter_map asked (match t.simple with And l -> l | node -> [ node ]) in
  List.map (fun ((_, path), c) -> (path, c)) (List.stable_sort (fun (a, _) (b, _) -> Stdlib.compare b a) (List.rev conditions))

let places t = List.map (fun (path, c) -> prepare (Field (path, c))) (telling t)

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
  let find (path, c) =
    let test = meets c and missing = missing c in
    let holds path = Path.exists path ~open_last:(opens c) ~missing test in
    Path.position (Path.parse path) ~holds ~missing:(if missing then Path.alone else Path.nowhere) ~at_end:(at_end c test)
  in
  let finds = List.map find (telling t) in
  fun doc -> List.find_map (fun find -> match find doc with i when i >= 0 -> Some i | _ -> None) finds
