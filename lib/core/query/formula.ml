open Term

type operator =
  | Add
  | Subtract
  | Multiply
  | Divide
  | Mod
  | Abs
  | Ceil
  | Floor
  | Round
  | Trunc
  | Sqrt
  | Exp
  | Ln
  | Log10
  | Log
  | Pow
  | Sigmoid
  | Sin
  | Cos
  | Tan
  | Asin
  | Acos
  | Atan
  | Atan2
  | Sinh
  | Cosh
  | Tanh
  | Asinh
  | Acosh
  | Atanh
  | To_radians
  | To_degrees
  | Equal
  | Different
  | Less
  | At_most
  | More
  | At_least
  | Compare
  | Both
  | Either
  | Not
  | Choose
  | First_there
  | After
  | Type_of
  | Is_number
  | Is_array
  | Size_in_bytes
  | Field_of
  | Array_of
  | Size
  | Element_at
  | First
  | Last
  | Is_among
  | Any
  | Every
  | Sum
  | Average
  | Least
  | Greatest
  | Deviation_of_all
  | Deviation_of_some
  | Clock_time
  | Year_of
  | Month_of
  | Day_of
  | Hour_of
  | Minute_of
  | Second_of
  | Millisecond_of
  | Weekday_of
  | Day_of_year
  | Week_of
  | Iso_weekday_of
  | Iso_week_of
  | Iso_year_of
  | Start_of
  | Text_of_date
  | Units_between

type step = Passes of int | Becomes of int
type over = { level : int; walk : int; steps : step array; value : int }

type node =
  | Unknown
  | Seldom
  | Constant of string
  | Field of int * int
  | Place of int
  | So_far of int
  | Outer of int * int
  | Along of Path.t * int
  | Object of string array * int array
  | Call of operator * int array
  | Over of operator * over
  | Reduce of { over : over; turns : int; first : int; next : int }
  | Meets of { test : Selector.test; asked : asked; value : int }

and asked = The_field | The_value | In_the_value

type rows = Documents | Elements_of of { input : int; loose : bool } | Turns_over of int
type level = { above : int; rows : rows; paths : Path.t array }
type t = { nodes : node array; levels : level array; results : int array; gates : int }

(* ---- limits -------------------------------------------------------------------------------------------- *)

(* Whoever computes a node calls itself for what that needs, and can have a small stack. What is larger than this is left to OCaml, which computes it as well,
   only not as fast. *)
let deepest = 100
let longest = 100
let most_nodes = 2000

(* The work of one expression, which can stand in an aggregation that has little to do. *)
let most_looks = 10_000

let is_long path = let rec go n (path : Path.t) = n > longest || Option.fold ~none:false ~some:(go (n + 1)) path.rest in go 1 path

exception Too_large

(* Only Expr.run knows what a stage does, and all documents have to go through that. *)
exception Not_known

(* ---- what grows ------------------------------------------------------------------------------------------ *)

(* What a row has at a path. It gets a number when all is known, for only then it is certain who needs it. *)
type it = At of Path.t | Is of node

(* A node with its number, the level that it belongs to, and which walk over each of the levels that have to be gone through before. The [height] is
   that of what it stands on, itself included. *)
type made = { number : int; it : it; level : int; height : int; walks : (int * int) list; fails : bool  (* or can, for some rows *); hash : int }

(* The elements of one array can be gone through for several reasons, all at once if they are wanted for the same rows. Of two parts of which one is not always
   needed that is not said: those have different numbers here. *)
type growing = { above : int; rows : rows; input : made option  (* of Elements_of *); reason : int }

(* Most have few parts, and an array for these is there at once: for any number of them somebody else has to be called. *)
let numbers_of number : made list -> int array = function
  | [] -> [||]
  | [ a ] -> [| number a |]
  | [ a; b ] -> let a = number a in [| a; number b |]
  | [ a; b; c ] -> let a = number a in let b = number b in [| a; b; number c |]
  | l -> Array.of_list (List.map number l)

let renumbered numbers = function
  | [||] -> [||]
  | [| a |] -> [| numbers.(a) |]
  | [| a; b |] -> [| numbers.(a); numbers.(b) |]
  | [| a; b; c |] -> [| numbers.(a); numbers.(b); numbers.(c) |]
  | l -> Array.map (fun n -> numbers.(n)) l

type building = {
  mutable nodes : made list;  (* the last one first *)
  mutable count : int;
  known : made list array;  (* the same by their hashes *)
  mutable levels : growing array;  (* so many of them are there: *)
  mutable n_levels : int;
  mutable reasons : int;
  mutable looks : int;
}

(* What is constant is so for the rows of all levels. *)
let anywhere = -1

let add_level b level =
  if b.n_levels = Array.length b.levels then b.levels <- Array.append b.levels (Array.make (b.n_levels + 3) level);
  b.levels.(b.n_levels) <- level;
  b.n_levels <- b.n_levels + 1

let look b =
  b.looks <- b.looks + 1;
  if b.looks > most_looks then raise_notrace Too_large

let is_unknown made = match made.it with Is (Unknown | Seldom) -> true | _ -> false
let mix hash n = (31 * hash) + n

(* Names are short, and nobody else is to be called for them. *)
let rec hash_of_path hash (path : Path.t) =
  let hash = ref (mix hash 0) in
  for i = 0 to String.length path.name - 1 do hash := mix !hash (Char.code path.name.[i]) done;
  match path.rest with None -> !hash | Some rest -> hash_of_path !hash rest

let hash_of level = function
  | At path -> hash_of_path level path
  | Is (Call (_, parts) | Object (_, parts)) -> Array.fold_left mix level parts
  (* the changes of all clocks in a zone are some thousand bytes *)
  | Is (Constant s) when String.length s > 256 -> mix level (String.length s)
  | Is (Meets { value; _ }) -> mix level value
  | Is node -> Hashtbl.hash node

(* There are functions in a test, and nobody can compare those. *)
let is_same a b =
  match (a, b) with
  | At a, At b -> Path.compare a b = 0
  | Is (Meets a), Is (Meets b) -> a.value = b.value && a.test == b.test
  | Is a, Is b -> a = b
  | At _, Is _ | Is _, At _ -> false

let height_on parts = 1 + List.fold_left (fun height made -> Int.max height made.height) 0 parts

let add b ?(walks = []) ?(fails = false) ?(height = 1) level it =
  look b;
  if height > deepest then raise_notrace Too_large;
  let hash = hash_of level it in
  let place = hash land (Array.length b.known - 1) in
  let rec find = function
    | made :: others -> if made.hash = hash && made.level = level && is_same made.it it then made else find others
    | [] ->
      if b.count = most_nodes then raise_notrace Too_large;
      let made = { number = b.count; it; level; height; walks; fails; hash } in
      b.count <- b.count + 1;
      b.nodes <- made :: b.nodes;
      b.known.(place) <- made :: b.known.(place);
      made
  in
  find b.known.(place)

let unknown b = add b anywhere (Is Unknown) ~fails:true
let seldom b = add b anywhere (Is Seldom) ~fails:true
let field b level path = add b level (At path)

let constant b v =
  if v == missing then add b anywhere (Is (Constant ""))
  else match Codec.encode (Document [ ("", v) ]) with s -> add b anywhere (Is (Constant s)) | exception Refused.Refused _ -> unknown b

(* What a row of this level has of a node: that which the row has where it belongs to. *)
let rec raised b level made =
  if made.level = level || made.level = anywhere then made
  else
    let { above; rows; _ } = b.levels.(level) in
    let made = match rows with Turns_over l when l = made.level -> made | _ -> raised b above made in
    add b level ~walks:made.walks ~fails:made.fails ~height:(height_on [ made ]) (Is (Outer (level, made.number)))

let later all others =
  let add all (level, walk) = if walk > Option.value ~default:0 (List.assoc_opt level all) then (level, walk) :: List.remove_assoc level all else all in
  List.fold_left add all others

let walks_of parts = List.fold_left (fun all made -> later all made.walks) [] parts

(* Each level is inside of those before it, as far as it has to do with them. *)
let innermost parts = List.fold_left (fun level made -> Int.max level made.level) 0 parts

(* Whether what every row needs is unknown. *)
let is_hopeless operator parts =
  match (operator, parts) with
  | (Both | Either | First_there), first :: _ -> is_unknown first
  | Choose, first :: _ ->
    let last = List.length parts - 1 in
    is_unknown first || List.for_all is_unknown (List.filteri (fun i _ -> i land 1 = 1 || i = last) parts)
  | _ -> List.exists is_unknown parts

(* These take whatever there is. All others refuse something. *)
let takes_all = function
  | Equal | Different | Less | At_most | More | At_least | Compare | Both | Either | Not | Choose | First_there | After | Type_of | Is_number | Is_array | Array_of -> true
  | _ -> false

let of_parts b ?(fails = false) parts make =
  let level = innermost parts in
  let parts = if level = 0 then parts else List.map (raised b level) parts in
  let numbers = numbers_of (fun part -> part.number) parts in
  add b level ~walks:(walks_of parts) ~fails:(fails || List.exists (fun part -> part.fails) parts) ~height:(height_on parts) (Is (make numbers))

let call b operator parts =
  if is_hopeless operator parts then unknown b else of_parts b ~fails:(not (takes_all operator)) parts (fun parts -> Call (operator, parts))

(* ---- lists -------------------------------------------------------------------------------------------------- *)

(* An array that nobody has made: the elements of another one that pass some tests, or what is computed for each. [bare] is the same as the value, but there can be
   nothing where that is null. *)
type each = If of made | As of made
type list_ = { level : int; steps : each list; value : made; bare : made }

let made_by = function If made | As made -> made
let step = function If made -> Passes made.number | As made -> Becomes made.number

let elements b ~above ~reason ?(loose = false) input =
  let input = raised b above input in
  let rec find level =
    look b;
    if level = b.n_levels then add_level b { above; rows = Elements_of { input = input.number; loose }; input = Some input; reason };
    let l = b.levels.(level) in
    let is_it = match l.rows with Elements_of its -> its.input = input.number && its.loose = loose && l.above = above && l.reason = reason | _ -> false in
    if is_it then level else find (level + 1)
  in
  let level = find 0 in
  let value = add b level (Is (Field (level, -1))) in
  { level; steps = []; value; bare = value }

(* What it needs that is found out by going over the same level has to be known before. *)
let over b l others make =
  let at = raised b l.level in
  let steps = List.map (function If made -> If (at made) | As made -> As (at made)) l.steps in
  let value = at l.value in
  let { above; input; _ } = b.levels.(l.level) in
  let parts = Option.to_list input @ (value :: List.map made_by steps) @ others in
  if List.exists is_unknown parts then unknown b
  else
    let walks = walks_of parts in
    let walk = 1 + Option.value ~default:0 (List.assoc_opt l.level walks) in
    let over = { level = l.level; walk; steps = Array.of_list (List.map step steps); value = value.number } in
    add b above ~walks:(later walks [ (l.level, walk) ]) ~fails:true ~height:(height_on parts) (Is (make over))

(* Who gives one of them as it is has to say null, and to all others both are the same. *)
let gathered b operator l =
  let l = match operator with First | Last -> l | _ -> { l with value = l.bare } in
  over b l [] (fun over -> Over (operator, over))

(* ---- parts of what is made ------------------------------------------------------------------------------------ *)

let path_of names = if List.compare_length_with names longest > 0 then raise_notrace Too_large else Path.of_names names
let rec names_in (path : Path.t) = path.name :: Option.fold ~none:[] ~some:names_in path.rest

let object_of b fields =
  let names, parts = List.split fields in
  if List.exists is_unknown parts then unknown b else of_parts b parts (fun parts -> Object (Array.of_list names, parts))

let part b n = List.nth b.nodes (b.count - 1 - n)

(* What there is to compute to know whether it fails. *)
let rec failing_in b made =
  match made.it with
  | _ when not made.fails -> []
  | Is (Object (_, parts)) -> List.concat_map (fun n -> failing_in b (part b n)) (Array.to_list parts)
  | _ -> [ made ]

(* A path in a field is another field, and what is in an object was there before that; whoever puts it in there has to say that it can fail. But with two names
   behind a path there can be an array between them, and what comes then depends on where one begins. *)
let rec along b names made =
  match (names, made.it) with
  | [], _ | _, Is (Unknown | Seldom) -> made
  | _, Is (Field (level, _)) -> field b level (path_of names)
  | _, At { name; rest = None; _ } -> field b made.level (path_of (name :: names))
  | name :: behind, Is (Object (all, parts)) -> (
    match Array.find_index (String.equal name) all with Some k -> along b behind (part b parts.(k)) | None -> constant b missing)
  | _ -> of_parts b [ made ] (fun parts -> Along (path_of names, parts.(0)))

(* ---- what stands in front -------------------------------------------------------------------------------------- *)

(* What a path begins with: a document as it comes, or what stages have made of it. *)
type root = Came | Replaced of made | Changed of { from : root; others : bool  (* these stay *); parts : (string * part) list }

(* What has become of a field. [Inside]: so in the document that is there, and in each one of an array. *)
and part = Kept | Gone | Made of made | Inside of (string * part) list

let rec is_made = function Made _ -> true | Inside parts -> List.exists (fun (_, part) -> is_made part) parts | Kept | Gone -> false
let rec all_made parts = List.concat_map (function _, Made made -> [ made ] | _, Inside parts -> all_made parts | _, (Kept | Gone) -> []) parts
let find_part b name parts =
  b.looks <- b.looks + (List.length parts / 32);
  List.find_map (fun (other, part) -> if String.equal other name then Some part else None) parts

(* What there is at a path once all stages are through. *)
let rec at b root names =
  look b;
  match root with
  | Came -> field b 0 (path_of names)
  (* it is a document, and so there was no array on the way to it *)
  | Replaced { it = At path; level; _ } -> field b level (path_of (names_in path @ names))
  | Replaced made -> along b names made
  | Changed { from; others; parts } -> at_part b from ~others parts ~before:[] names

(* The names [before] lead to a document with these parts. If there is an array each document in it has them, and what the path finds in all of these
   is left to OCaml: one question about the whole way is enough for that. *)
and at_part b from ~others parts ~before names =
  let name = List.hd names and behind = List.tl names in
  let of_one made = if before = [] then made else call b Choose [ call b Is_array [ at b from before ]; seldom b; made ] in
  match find_part b name parts with
  | Some Kept -> at b from (before @ names)
  | None when others -> at b from (before @ names)
  | None | Some Gone -> of_one (constant b missing)
  | Some (Made made) -> of_one (along b behind made)
  | Some (Inside parts) ->
    let before = before @ [ name ] in
    if behind = [] then whole_part b from ~others parts ~before else at_part b from ~others parts ~before behind

(* The document itself. What a stage makes comes behind all that it keeps, and that has the order that it had: so nobody has to look for it if it is
   only one. Where all others stay only OCaml knows them, unless there was no document. *)
and whole_part b from ~others parts ~before =
  let value (name, part) =
    let before = before @ [ name ] in
    (name, match part with Kept | Gone -> at b from before | Made made -> made | Inside parts -> whole_part b from ~others parts ~before)
  in
  let made = List.filter (fun (_, part) -> is_made part) parts in
  let of_document =
    if others then unknown b
    else match List.partition (function _, (Kept | Inside _) -> true | _, (Gone | Made _) -> false) parts with
      | [], made -> object_of b (List.map value made)
      | [ ((_, part) as one) ], made when one == List.hd parts || not (is_made part) -> object_of b (List.map value (one :: made))
      | _ -> unknown b
  in
  if before = [] then of_document
  else
    let there = at b from before in
    let is kind = call b Equal [ call b Type_of [ there ]; constant b (String kind) ] in
    let of_nothing = if made <> [] then object_of b (List.map value made) else if others then there else constant b missing in
    call b Choose ([ is "array"; seldom b ] @ (if of_document == of_nothing then [] else [ is "object"; of_document ]) @ [ of_nothing ])

let whole b = function
  | Came -> add b 0 (Is (Field (0, -1)))
  | Replaced made -> made
  | Changed { from; others; parts } -> whole_part b from ~others parts ~before:[]

(* ---- what a selector asks ------------------------------------------------------------------------------------------ *)

let rec each_condition ~others holds : Selector.test -> bool = function
  | At { condition; _ } | Value { condition; _ } -> holds condition
  | All l | Any l | Not_all l | None_of l -> List.for_all (each_condition ~others holds) l
  | Whole _ | Asks _ | Runs _ -> others

let rec is_by collation : Selector.condition -> bool = function
  | Collated { by; _ } -> Option.fold ~none:false ~some:(( == ) by) collation
  | Not l | Element { inner = Itself l; _ } -> List.for_all (is_by collation) l
  | Element { inner = Within test; _ } -> each_condition ~others:true (is_by collation) test
  | _ -> true

let rec is_asked_there : Selector.condition -> bool = function
  | Eq _ | Lt _ | Lte _ | Gt _ | Gte _ | Exists | Type _ | Size _ | Never | Beyond _ -> true
  | In (_, patterns) -> List.for_all Pattern.is_text patterns
  | Regex pattern -> Pattern.is_text pattern
  | Mod _ | Bits _ | Place _ | Near _ -> false
  | Collated { condition; _ } -> is_asked_there condition
  | Not l | Element { inner = Itself l; _ } -> List.for_all is_asked_there l
  | Element { inner = Within test; _ } -> each_condition ~others:false is_asked_there test

(* One of them, and whether it holds where there is nothing. *)
type condition = { test : Selector.test; missing : bool }

let on path { test; _ } : Selector.test = match test with At at when not (is_long path) -> At { at with path } | _ -> raise_notrace Not_known
let under names path = Option.get (Path.under names path)
let meets b asked value test = if is_unknown value then unknown b else of_parts b [ value ] (fun parts -> Meets { test; asked; value = parts.(0) })
let of_field b path c = meets b The_field (field b 0 (Path.unnumbered path)) (on path c)

(* The path goes on in something that is made, or it ends with that. *)
let rec inside b (path : Path.t option) c made =
  match (path, made.it) with
  | _, At { name; rest = None; _ } -> of_field b (under [ name ] path) c
  | Some path, Is (Field (0, -1)) -> of_field b path c
  | Some { name; rest; _ }, Is (Object (names, parts)) -> (
    match Array.find_index (String.equal name) names with Some k -> inside b rest c (part b parts.(k)) | None -> constant b (Bool c.missing))
  | Some path, _ -> meets b In_the_value made (on path c)
  | None, _ -> meets b The_value made c.test

(* What [at] is for an expression this is for a condition. *)
let rec met b root (path : Path.t) c =
  look b;
  match root with
  | Came -> of_field b path c
  | Replaced { it = At names; _ } -> of_field b (under (names_in names) (Some path)) c
  | Replaced made -> inside b (Some path) c made
  | Changed { from; others; parts } -> met_in_part b from ~others parts ~before:[] path c

(* In an array each document has these parts, and only OCaml knows what that means for the condition, unless it finds the same as before or nothing. But for
   one that holds where there is nothing it matters how many documents there are, and a number in the path can be that of one of them. *)
and met_in_part b from ~others parts ~before (path : Path.t) c =
  let of_one made = if before = [] then made else call b Choose [ call b Is_array [ at b from before ]; seldom b; made ] in
  let of_all made = if c.missing || path.index >= 0 then of_one made else made in
  match find_part b path.name parts with
  | Some Kept -> of_all (met b from (under before (Some path)) c)
  | None when others -> of_all (met b from (under before (Some path)) c)
  | None | Some Gone -> of_all (constant b (Bool c.missing))
  | Some (Made made) -> of_one (inside b path.rest c made)
  | Some (Inside parts) -> (
    let before = before @ [ path.name ] in
    match path.rest with
    | None -> meets b The_value (whole_part b from ~others parts ~before) c.test
    | Some rest -> met_in_part b from ~others parts ~before rest c)

(* ---- dates ------------------------------------------------------------------------------------------------------ *)

(* The numbers in the bytes of a value, for nobody but C. *)
let packed numbers =
  let data = Bytes.create (8 * List.length numbers) in
  List.iteri (fun i n -> Bytes.set_int64_le data (8 * i) n) numbers;
  Codec.encode (Document [ ("", Binary { subtype = 0; data = Bytes.unsafe_to_string data }) ])

type clocks = string

let clocks changes ~until =
  packed (List.concat_map (fun (since, ahead, is_summer) -> [ since; Int64.of_int ((2 * ahead) + Bool.to_int is_summer) ]) changes @ [ until; 0L ])

let furthest = 0x4000000000000L
let clocks_of : (Calendar.zone -> clocks option) ref = ref (fun _ -> None)
let always ahead = clocks [ (Int64.min_int, ahead, false) ] ~until:furthest
let of_utc = always 0
let if_right read s = match read s with v -> Some v | exception Refused.Refused _ -> None

(* A zone that is the same for all documents, if it is known when its clocks are changed. *)
let zone_in : Term.t option -> (Calendar.zone * clocks) option = function
  | None -> Some (Calendar.utc, of_utc)
  | Some (Constant (String name)) ->
    let is_fixed = match name with "" -> false | "UTC" | "GMT" | "Etc/UTC" -> true | _ -> name.[0] = '+' || name.[0] = '-' in
    let clocks (zone : Calendar.zone) = if is_fixed then Some (always (zone.ahead 0L)) else !clocks_of zone in
    Option.bind (if_right Calendar.zone name) (fun zone -> Option.map (fun clocks -> (zone, clocks)) (clocks zone))
  | Some _ -> None

let a_day = 86_400_000L

(* How C counts units of time: from where on and by how many, in milliseconds, in days or in months, and first of all whether it is by days. Nothing if a bin
   is larger than anybody asks for, or if the clocks in the zone have not shown the midnight with which 2000 began, or twice. *)
let counted (zone : Calendar.zone) (part : string -> Term.t option) =
  let ( let* ) = Option.bind in
  let* unit = match part "unit" with Some (Constant (String s)) -> if_right Calendar.unit_ s | _ -> None in
  let* bin = match part "binSize" with None -> Some 1L | Some (Constant v) -> Num.to_int64 v | Some _ -> None in
  let* week_start =
    match (unit, part "startOfWeek") with Week, Some (Constant (String day)) -> Date_text.weekday day | Week, Some _ -> None | _ -> Some 0
  in
  let origin = Calendar.origin unit ~week_start and is_day = not (Calendar.is_clock unit) in
  let midnight = Int64.mul (Int64.of_int origin) a_day in
  let start = Calendar.global ~from:0L zone midnight in
  let is_certain = Int64.add start (Int64.of_int (zone.ahead start)) = midnight && Calendar.global ~from:start zone midnight = start in
  let kind, since, most =
    if not is_day then (0L, start, furthest) else match unit with Week | Day -> (1L, Int64.of_int origin, 100_000L) | _ -> (2L, 0L, 24_000L)
  in
  let size = Calendar.size unit in
  if is_certain && bin > 0L && bin <= Int64.div most size then
    Some (is_day, packed [ kind; Int64.mul bin size; since; (if zone.is_summer start then 1L else 0L) ])
  else None

let rec asks_how_far format from =
  match String.index_from_opt format from '%' with
  | Some i when i + 1 < String.length format -> format.[i + 1] = 'z' || format.[i + 1] = 'Z' || asks_how_far format (i + 2)
  | _ -> false

(* ---- terms ------------------------------------------------------------------------------------------------------ *)

type env = { slots : (int * made) list; reason : int; root : root }

let apart b env =
  b.reasons <- b.reasons + 1;
  { env with reason = b.reasons }

let operator_of : string -> operator option = function
  | "$add" -> Some Add
  | "$subtract" -> Some Subtract
  | "$multiply" -> Some Multiply
  | "$divide" -> Some Divide
  | "$mod" -> Some Mod
  | "$abs" -> Some Abs
  | "$ceil" -> Some Ceil
  | "$floor" -> Some Floor
  | "$round" -> Some Round
  | "$trunc" -> Some Trunc
  | "$sqrt" -> Some Sqrt
  | "$exp" -> Some Exp
  | "$ln" -> Some Ln
  | "$log10" -> Some Log10
  | "$log" -> Some Log
  | "$pow" -> Some Pow
  | "$sigmoid" -> Some Sigmoid
  | "$sin" -> Some Sin
  | "$cos" -> Some Cos
  | "$tan" -> Some Tan
  | "$asin" -> Some Asin
  | "$acos" -> Some Acos
  | "$atan" -> Some Atan
  | "$atan2" -> Some Atan2
  | "$sinh" -> Some Sinh
  | "$cosh" -> Some Cosh
  | "$tanh" -> Some Tanh
  | "$asinh" -> Some Asinh
  | "$acosh" -> Some Acosh
  | "$atanh" -> Some Atanh
  | "$degreesToRadians" -> Some To_radians
  | "$radiansToDegrees" -> Some To_degrees
  | "$eq" -> Some Equal
  | "$ne" -> Some Different
  | "$lt" -> Some Less
  | "$lte" -> Some At_most
  | "$gt" -> Some More
  | "$gte" -> Some At_least
  | "$cmp" -> Some Compare
  | "$and" -> Some Both
  | "$or" -> Some Either
  | "$not" -> Some Not
  | "$cond" -> Some Choose
  | "$switch" -> Some Choose
  | "$ifNull" -> Some First_there
  | "$type" -> Some Type_of
  | "$isNumber" -> Some Is_number
  | "$isArray" -> Some Is_array
  | "$bsonSize" -> Some Size_in_bytes
  | "$getField" -> Some Field_of
  | "$size" -> Some Size
  | "$arrayElemAt" -> Some Element_at
  | "$first" -> Some First
  | "$last" -> Some Last
  | "$in" -> Some Is_among
  | "$anyElementTrue" -> Some Any
  | "$allElementsTrue" -> Some Every
  | "$sum" -> Some Sum
  | "$avg" -> Some Average
  | "$min" -> Some Least
  | "$max" -> Some Greatest
  | "$stdDevPop" -> Some Deviation_of_all
  | "$stdDevSamp" -> Some Deviation_of_some
  | _ -> None

let parts_of : form -> Term.t list = function
  | Other | Always _ | Root | Cell _ | Slot _ -> []
  | Along (_, t) | Between (t, _, _) -> [ t ]
  | Operator (_, l) | Elements l | Loop (_, _, l) -> l
  | Named (_, l) | Object l -> List.map snd l
  | Let (vars, body) -> body :: List.map snd vars

(* the innermost level of which it says something *)
let rec level_in b env (t : Term.t) =
  look b;
  match t with
  | Constant _ -> 0
  | Computed { form = Slot n; _ } -> Option.fold ~none:0 ~some:(fun (made : made) -> Int.max 0 made.level) (List.assoc_opt n env.slots)
  | Computed { form; _ } -> List.fold_left (fun level t -> Int.max level (level_in b env t)) 0 (parts_of form)

let rec names_slot b slot (t : Term.t) =
  look b;
  match t with Constant _ -> false | Computed { form = Slot n; _ } -> n = slot | Computed { form; _ } -> List.exists (names_slot b slot) (parts_of form)

(* It needs no document, and no variable but those that somebody sets before all is computed. *)
let rec is_fixed b (t : Term.t) =
  look b;
  match t with
  | Constant _ | Computed { form = Always _ | Cell _; _ } -> true
  | Computed { form = Other | Root | Slot _ | Let _ | Loop _; _ } -> false
  | Computed { form = Along (_, t); _ } -> is_fixed b t
  | Computed { form; _ } -> List.for_all (is_fixed b) (parts_of form)

(* behind the size there are the type, the name, which is a zero, and the size of the text, and behind it two zeros *)
let text_in constant = String.sub constant 10 (String.length constant - 12)

let rec node b env (t : Term.t) =
  look b;
  match t with
  | Constant v | Computed { form = Always v; _ } -> constant b v
  | Computed { form = Along (names, Computed { form = Root; _ }); _ } -> at b env.root names
  | t when is_fixed b t -> ( match value (nowhere ()) t with v -> constant b v | exception Refused.Refused _ -> seldom b)
  | Computed { form; _ } -> (
    match form with
    | Root -> whole b env.root
    | Slot n -> List.assoc n env.slots
    | Along (names, t) -> along b names (node b env t)
    | Object fields -> object_of b (List.map (fun (name, t) -> (name, node b env t)) fields)
    | Elements l -> call b Array_of (List.map (node b env) l)
    | Let (vars, body) -> let_ b env vars body
    | Loop _ -> ( match list b env ~above:(level_in b env t) t with Some l -> gathered b Array_of l | None -> reduce b env t)
    | Operator (op, l) -> ( match operator_of op with Some op -> operator b env op l | None -> unknown b)
    | Between (t, bounds, default) -> between b (node b env t) bounds default
    | Named (op, parts) -> of_date b env op parts
    | Other | Always _ | Cell _ -> unknown b)

(* All variables are computed, whether the rest needs them or not. *)
and let_ b env vars body =
  let vars = List.map (fun (slot, t) -> (slot, node b env t)) vars in
  let body = node b { env with slots = List.rev_append vars env.slots } body in
  match List.concat_map (fun (_, made) -> failing_in b made) vars with [] -> body | failing -> call b After (failing @ [ body ])

(* A search among the bounds, which is short however many there are. *)
and between b made bounds default =
  let last = Array.length bounds - 1 and is_below i = call b Less [ made; constant b bounds.(i) ] in
  let other = match default with Some key -> constant b key | None -> seldom b in
  let rec among low high =
    let middle = (low + high) / 2 in
    if middle = low then constant b bounds.(low) else call b Choose [ is_below middle; among low middle; among middle high ]
  in
  call b Choose [ is_below 0; other; is_below last; among 0 last; other ]

(* C has to have the zone, the unit and the format before it sees a document. *)
and of_date b env op (parts : (string * Term.t) list) =
  let part name = List.assoc_opt name parts in
  let date name = Option.fold ~none:(unknown b) ~some:(node b env) (part name) in
  match zone_in (part "timezone") with
  | None -> unknown b
  | Some (zone, clocks) -> (
    let fixed s = add b anywhere (Is (Constant s)) in
    let clocks = fixed clocks in
    let shown date = call b Clock_time [ date; clocks ] in
    let part_of operator = call b operator [ shown (date "date") ] in
    match op with
    | "$year" -> part_of Year_of
    | "$month" -> part_of Month_of
    | "$dayOfMonth" -> part_of Day_of
    | "$hour" -> part_of Hour_of
    | "$minute" -> part_of Minute_of
    | "$second" -> part_of Second_of
    | "$millisecond" -> part_of Millisecond_of
    | "$dayOfWeek" -> part_of Weekday_of
    | "$dayOfYear" -> part_of Day_of_year
    | "$week" -> part_of Week_of
    | "$isoDayOfWeek" -> part_of Iso_weekday_of
    | "$isoWeek" -> part_of Iso_week_of
    | "$isoWeekYear" -> part_of Iso_year_of
    | "$dateToString" -> text_of_date b env zone (date "date") ~shown part
    | "$dateTrunc" -> (
      let date = date "date" in
      match counted zone part with
      | None -> unknown b
      | Some (false, how) -> call b Start_of [ date; fixed how ]
      | Some (true, how) -> call b Start_of [ shown date; fixed how; clocks ])
    | "$dateDiff" -> (
      let from = date "startDate" in
      let until = date "endDate" in
      match counted zone part with
      | None -> unknown b
      | Some (is_day, how) -> call b Units_between ([ shown from; shown until; fixed how ] @ if is_day then [] else [ from; until ]))
    | _ -> unknown b)

(* What stands there for a null is only computed where there is one. *)
and text_of_date b env zone date ~shown part =
  let format =
    match part "format" with
    | None -> Some (if zone == Calendar.utc then "%Y-%m-%dT%H:%M:%S.%LZ" else "%Y-%m-%dT%H:%M:%S.%L")
    | Some (Constant (String s)) -> Option.map (Fun.const s) (if_right Date_text.format s)
    | Some _ -> None
  in
  match format with
  | None -> unknown b
  | Some format -> (
    let text = call b Text_of_date ([ shown date; constant b (String format) ] @ if asks_how_far format 0 then [ date ] else []) in
    match part "onNull" with None -> text | Some t -> call b First_there [ text; node b (apart b env) t ])

and operator b env (op : operator) (l : Term.t list) =
  let lazily = List.map (fun t -> node b (apart b env) t) in
  match (op, l) with
  | (Both | Either | First_there), first :: others -> let first = node b env first in call b op (first :: lazily others)
  | Choose, first :: others ->
    let first = node b env first in
    let others = lazily others in
    (* it fails if no test holds and there is nothing for that *)
    call b op ((first :: others) @ if List.length l land 1 = 0 then [ seldom b ] else [])
  | Field_of, [ name; input ] ->
    let input = node b env input in
    field_of b (node b env name) input
  | Element_at, [ t; Constant (Int ((0 | -1) as i)) ] -> operator b env (if i = 0 then First else Last) [ t ]
  | (Sum | Average | Least | Greatest | Deviation_of_all | Deviation_of_some), [ t ] -> fold b env op t
  | (Size | First | Last), [ t ] -> ( match list b env ~above:(level_in b env t) t with Some l -> gathered b op l | None -> call b op [ node b env t ])
  | (Any | Every), [ t ] -> (
    match list b env ~above:(level_in b env t) t with
    | Some l -> gathered b op l
    | None -> let made = node b env t in gathered b op (elements b ~above:(innermost [ made ]) ~reason:env.reason made))
  | _ -> call b op (List.map (node b env) l)

and field_of b name input =
  match (name.it, input.it) with
  | Is (Constant s), Is (Field (0, _)) when s <> "" && s.[4] = '\002' && not (String.contains (text_in s) '\000') -> field b 0 (Path.of_names [ text_in s ])
  | _ -> call b Field_of [ name; input ]

(* A single argument is an array with all that is wanted, or the only one that is. A path can go through an array of documents: then those are gone through,
   and nobody makes another array of what they have there. *)
and fold b env op t =
  match list b env ~above:(level_in b env t) t with
  | Some l -> gathered b op l
  | None -> (
    let made = node b env t in
    let above = innermost [ made ] in
    let elements = elements b ~above ~reason:env.reason in
    let whole = gathered b op (elements ~loose:true made) in
    let rec ways before = function
      | name :: (_ :: _ as behind) ->
        let before = before @ [ name ] in
        let there = field b above (path_of before) in
        let l = elements there in
        let each = gathered b op { l with bare = field b l.level (path_of behind) } in
        call b Is_array [ there ] :: each :: ways before behind
      | _ -> [ whole ]
    in
    match made.it with
    | At path -> ( match ways [] (names_in path) with [ made ] -> made | parts -> call b Choose parts)
    | Is _ -> whole)

(* ---- loops ---- *)

and list b env ~above (t : Term.t) =
  match t with
  | Computed { form = Loop ("$map", slot, [ input; body ]); _ } ->
    let l, env = within b env ~above slot ~place:(slot + 1) input body in
    let bare = node b env body in
    Some { l with steps = l.steps @ [ As bare ]; value = call b First_there [ bare; constant b Null ]; bare }
  | Computed { form = Loop ("$filter", slot, [ input; test; Constant Null ]); _ } ->
    let l, env = within b env ~above slot ~place:(slot + 1) input test in
    Some { l with steps = l.steps @ [ If (node b env test) ] }
  | _ -> None

(* A loop over what another one gives goes over the same elements. But where that one has left some out, the others have other places. *)
and within b env ~above slot ~place input body =
  look b;
  let elements = elements b ~above ~reason:env.reason in
  let l =
    match list b env ~above input with
    | None -> elements (node b env input)
    | Some l -> if List.exists (function If _ -> true | As _ -> false) l.steps && names_slot b place body then elements (gathered b Array_of l) else l
  in
  (l, { env with slots = (slot, l.value) :: (place, add b l.level (Is (Place l.level))) :: env.slots })

and reduce b env (t : Term.t) =
  match t with
  | Computed { form = Loop ("$reduce", slot, [ input; body; first ]); _ } ->
    let above = level_in b env t in
    let l, inner = within b env ~above slot ~place:(slot + 2) input body in
    let first = raised b above (node b env first) in
    let turns = b.n_levels in
    add_level b { above; rows = Turns_over l.level; input = None; reason = 0 };
    let so_far = add b turns (Is (So_far turns)) in
    let next = raised b turns (node b { inner with slots = (slot + 1, so_far) :: inner.slots } body) in
    over b l [ first; next ] (fun over -> Reduce { over; turns; first = first.number; next = next.number })
  | _ -> unknown b

(* ---- the whole ---------------------------------------------------------------------------------------------------- *)

(* the nodes and levels that one says something of *)
let look_at b ~node ~level =
  let over (o : over) =
    level o.level;
    Option.iter (fun made -> node made.number) (b.levels.(o.level)).input;
    Array.iter (function Passes n | Becomes n -> node n) o.steps;
    node o.value
  in
  function
  | Unknown | Seldom | Constant _ | Field _ | Place _ | So_far _ -> ()
  | Outer (_, n) | Along (_, n) -> node n
  | Object (_, parts) | Call (_, parts) -> Array.iter node parts
  | Over (_, o) -> over o
  | Reduce { over = o; turns; first; next } -> over o; level turns; node first; node next
  | Meets { value; _ } -> node value

(* Many nodes were only on the way to others, and their fields and levels are not needed either. Those that are get the numbers that they have then. *)
let finish b ~field ~gates results : t =
  let nodes = Array.make b.count (-1) and levels = Array.make b.n_levels (-1) in
  let need_node n = nodes.(n) <- 0 and need_level n = if n >= 0 then levels.(n) <- 0 in
  need_level 0;
  List.iter (Option.iter (fun made -> need_node made.number)) results;
  let look_at = look_at b ~node:need_node ~level:need_level in
  let needed all made =
    if nodes.(made.number) < 0 then all
    else begin
      need_level made.level;
      (match made.it with At _ -> () | Is node -> look_at node);
      made :: all
    end
  in
  let needed = List.fold_left needed [] b.nodes in
  List.iteri (fun i made -> nodes.(made.number) <- i) needed;
  let n_levels = Array.fold_left (fun next n -> if n < 0 then next else next + 1) 0 levels in
  ignore (Array.fold_left (fun (i, next) n -> if n < 0 then (i + 1, next) else (levels.(i) <- next; (i + 1, next + 1))) (0, 0) levels);
  let paths = Array.make n_levels [] and fields = Array.make n_levels 0 in
  let field_of level path =
    if level = 0 then field path
    else begin
      let k = fields.(level) in
      paths.(level) <- path :: paths.(level);
      fields.(level) <- k + 1;
      k
    end
  in
  let over (o : over) =
    let step = function Passes n -> Passes nodes.(n) | Becomes n -> Becomes nodes.(n) in
    { o with level = levels.(o.level); steps = Array.map step o.steps; value = nodes.(o.value) }
  in
  let all = renumbered nodes in
  let node made =
    match made.it with
    | At path -> let level = levels.(made.level) in Field (level, field_of level path)
    | Is ((Unknown | Seldom | Constant _) as node) -> node
    | Is (Field (level, k)) -> Field (levels.(level), k)
    | Is (Place level) -> Place levels.(level)
    | Is (So_far level) -> So_far levels.(level)
    | Is (Outer (level, n)) -> Outer (levels.(level), nodes.(n))
    | Is (Along (path, n)) -> Along (path, nodes.(n))
    | Is (Object (names, parts)) -> Object (names, all parts)
    | Is (Call (op, parts)) -> Call (op, all parts)
    | Is (Over (op, o)) -> Over (op, over o)
    | Is (Reduce { over = o; turns; first; next }) -> Reduce { over = over o; turns = levels.(turns); first = nodes.(first); next = nodes.(next) }
    | Is (Meets meets) -> Meets { meets with value = nodes.(meets.value) }
  in
  let made = Array.of_list (List.map node needed) in
  let level i : level =
    let { above; rows; _ } = b.levels.(i) in
    let rows =
      match rows with
      | Documents -> Documents
      | Elements_of { input; loose } -> Elements_of { input = nodes.(input); loose }
      | Turns_over level -> Turns_over levels.(level)
    in
    { above = (if i = 0 then -1 else levels.(above)); rows; paths = Array.of_list (List.rev paths.(levels.(i))) }
  in
  { nodes = made;
    levels = Array.of_list (List.filter_map (fun i -> if levels.(i) < 0 then None else Some (level i)) (List.init b.n_levels Fun.id));
    results = Array.of_list (List.map (Option.fold ~none:(-1) ~some:(fun made -> nodes.(made.number))) results);
    gates }

let begin_ () =
  let documents = { above = -1; rows = Documents; input = None; reason = 0 } in
  { nodes = []; count = 0; known = Array.make 32 []; levels = [| documents |]; n_levels = 1; reasons = 0; looks = 0 }

(* Of an expression that is too large nothing stays, and the others are what they would be without it. *)
let one b root e =
  let { nodes; count; levels; n_levels; _ } = b in
  b.looks <- 0;
  match node b { slots = []; reason = 0; root } (Expr.term e) with
  | made -> if is_unknown made then None else Some made
  | exception Too_large ->
    b.nodes <- nodes;
    b.count <- count;
    Array.iteri (fun i l -> b.known.(i) <- List.filter (fun made -> made.number < count) l) b.known;
    b.levels <- levels;
    b.n_levels <- n_levels;
    None

(* Where the stages have come to: what is there, when a document goes on, and what can fail since the last one that asked for something. *)
type front = { root : root; gates : made list; failing : made list }

(* What goes over arrays is left to OCaml here: there is no use in it if that has to compute all the rest as well. *)
let known b root e = match one b root e with Some made when b.n_levels = 1 -> made | _ -> raise_notrace Not_known

let rec holds b collation root : Selector.test -> made = function
  | Asks e | Value { expr = e; _ } -> known b root e
  | At { path; missing; condition; _ } as test when is_by collation condition && is_asked_there condition -> met b root path { test; missing }
  | At _ | Whole _ | Runs _ -> raise_notrace Not_known
  | All l -> call b Both (List.map (holds b collation root) l)
  | Any l -> call b Either (List.map (holds b collation root) l)
  | Not_all l -> call b Not [ holds b collation root (All l) ]
  | None_of l -> call b Not [ holds b collation root (Any l) ]

(* It is open if nothing fails and this holds. *)
let gate b failing made =
  let made = if failing = [] then made else call b After (failing @ [ made ]) in
  if is_unknown made then raise_notrace Not_known else made

let rec parts_of_tree b root (tree : Projection.tree) =
  let part : Projection.node -> part = function
    | Keep -> Kept
    | Drop -> Gone
    | Compute { expr; _ } -> Made (known b root expr)
    | Tree tree -> Inside (parts_of_tree b root tree)
    | First _ -> raise_notrace Not_known
  in
  List.map (fun (name, node) -> (name, part node)) tree.nodes

let through b collation { root; gates; failing } (stage : Pipeline.stage) =
  match stage.kind with
  | Match { asks; _ } -> { root; gates = gate b failing (holds b collation root (Matcher.test asks)) :: gates; failing = [] }
  | Change (Some (Fields p)) ->
    let parts = parts_of_tree b root (Projection.tree p) in
    { root = Changed { from = root; others = Projection.fate p "" = Stays; parts }; gates; failing = failing @ List.concat_map (failing_in b) (all_made parts) }
  | Change (Some (Root e)) ->
    let made = known b root e in
    let is_document () = call b Choose [ call b Equal [ call b Type_of [ made ]; constant b (String "object") ]; constant b (Bool true); seldom b ] in
    { root = Replaced made; gates; failing = (failing @ match made.it with Is (Object _) -> failing_in b made | _ -> [ is_document () ]) }
  | _ -> raise_notrace Not_known

let compile ~field ?collation ?test ?(front = []) ?(is_told = Fun.const true) exprs =
  let b = begin_ () in
  let made () =
    let gates = Option.to_list (Option.map (holds b collation Came) test) in
    let { root; gates; failing } = List.fold_left (through b collation) { root = Came; gates; failing = [] } front in
    let results = List.map (one b root) exprs in
    let told = List.filteri (fun k _ -> is_told k) results in
    let failing = List.filter (fun made -> not (List.memq made (List.filter_map Fun.id told))) failing in
    let gates = if failing = [] then gates else gate b failing (constant b (Bool true)) :: gates in
    finish b ~field ~gates:(List.length gates) (List.rev_append (List.map Option.some gates) results)
  in
  match made () with made -> Some made | exception (Too_large | Not_known) -> None

let%fixture expression json = Expr.compile (Option.get (Bson.get (Ejson.of_string ("{\"e\":" ^ json ^ "}")) "e"))

let%fixture compiled ?front ?is_told exprs =
  let paths = Dynarray.create () in
  let field p = match List.find_index (( = ) p) (Dynarray.to_list paths) with Some n -> n | None -> Dynarray.add_last paths p; Dynarray.length paths - 1 in
  Option.map (fun formula -> (formula, List.map Path.to_string (Dynarray.to_list paths))) (compile ~field ?front ?is_told exprs)

(* the nodes that some expressions are made of, the fields that they need, and which node each expression is, behind the gates *)
let%fixture is ?front ?is_told ?(gates = 0) exprs ~fields ?levels ~results nodes =
  let formula, paths = Option.get (compiled ?front ?is_told (List.map expression exprs)) in
  Hunt_unit.check_eq "gates" ~show:string_of_int ~expected:gates ~got:formula.gates;
  Hunt_unit.check_eq "fields" ~show:(String.concat " ") ~expected:fields ~got:paths;
  Hunt_unit.check "nodes" (formula.nodes = Array.of_list nodes);
  Option.iter (fun levels -> Hunt_unit.check "levels" (formula.levels = Array.of_list ({ above = -1; rows = Documents; paths = [||] } :: levels))) levels;
  Hunt_unit.check "results" (formula.results = Array.of_list results)

let%test_unit "what occurs twice is one node" =
  is [ {|{"$multiply": ["$price", "$count"]}|}; {|{"$multiply": [{"$multiply": ["$price", "$count"]}, "$rate"]}|}; {|"$count"|} ]
    ~fields:[ "price"; "count"; "rate" ] ~levels:[] ~results:[ 2; 4; 1 ]
    [ Field (0, 0); Field (0, 1); Call (Multiply, [| 0; 1 |]); Field (0, 2); Call (Multiply, [| 2; 3 |]) ]

let%fixture int n = Constant (Codec.encode (Bson.doc [ ("", Bson.int n) ]))

let%test_unit "what is constant is computed at once" =
  is [ {|{"$add": ["$a", {"$multiply": [2, 3]}]}|} ] ~fields:[ "a" ] ~results:[ 2 ] [ Field (0, 0); int 6; Call (Add, [| 0; 1 |]) ];
  is [ {|{"$cond": [{"$gt": [2, 1]}, "$a", "$b"]}|} ] ~fields:[ "a" ] ~results:[ 0 ] [ Field (0, 0) ];
  is [ {|{"$getField": "a.b"}|}; {|"$a.b"|} ] ~fields:[ "a.b"; "a.b" ] ~results:[ 0; 1 ] [ Field (0, 0); Field (0, 1) ]

let%test_unit "one that nobody but OCaml knows harms no other" =
  let unknown = {|{"$dateToParts": {"date": "$d"}}|} in
  is [ unknown; {|"$a"|}; Printf.sprintf {|{"$add": ["$b", {"$size": [[%s]]}]}|} unknown ] ~fields:[ "a" ] ~results:[ -1; 0; -1 ] [ Field (0, 0) ];
  (* but where it is not always needed, only those are who need it *)
  is [ Printf.sprintf {|{"$ifNull": ["$a", %s]}|} unknown ] ~fields:[ "a" ] ~results:[ 2 ] [ Field (0, 0); Unknown; Call (First_there, [| 0; 1 |]) ];
  (* and one with neither a test that holds nor a default is an error *)
  is [ {|{"$switch": {"branches": [{"case": "$a", "then": "$b"}]}}|} ] ~fields:[ "a"; "b" ] ~results:[ 3 ]
    [ Field (0, 0); Field (0, 1); Seldom; Call (Choose, [| 0; 1; 2 |]) ]

let%fixture path name = Path.of_names (String.split_on_char '.' name)
let%fixture elements_of ?(loose = false) input paths = { above = 0; rows = Elements_of { input; loose }; paths = Array.of_list (List.map path paths) }

let%test_unit "what is the same for all elements is computed once for each document" =
  is [ {|{"$map": {"input": "$items", "in": {"$multiply": ["$$this.p", {"$add": ["$a", "$b"]}]}}}|} ]
    ~fields:[ "items"; "a"; "b" ] ~levels:[ elements_of 0 [ "p" ] ] ~results:[ 7 ]
    [ Field (0, 0); Field (1, 0); Field (0, 1); Field (0, 2); Call (Add, [| 2; 3 |]); Outer (1, 4); Call (Multiply, [| 1; 5 |]);
      Over (Array_of, { level = 1; walk = 1; steps = [| Becomes 6 |]; value = 6 }) ]

let%test_unit "one loop goes on with what another one gives" =
  is [ {|{"$sum": {"$map": {"input": {"$filter": {"input": "$items", "cond": "$$this.x"}}, "in": "$$this.p"}}}|} ]
    ~fields:[ "items" ] ~levels:[ elements_of 0 [ "x"; "p" ] ] ~results:[ 3 ]
    [ Field (0, 0); Field (1, 0); Field (1, 1); Over (Sum, { level = 1; walk = 1; steps = [| Passes 1; Becomes 2 |]; value = 2 }) ];
  (* two sums need the same elements *)
  is [ {|{"$sum": {"$map": {"input": "$items", "in": "$$this.p"}}}|}; {|{"$max": {"$map": {"input": "$items", "in": "$$this.q"}}}|} ]
    ~fields:[ "items" ] ~levels:[ elements_of 0 [ "p"; "q" ] ] ~results:[ 2; 4 ]
    [ Field (0, 0); Field (1, 0); Over (Sum, { level = 1; walk = 1; steps = [| Becomes 1 |]; value = 1 }); Field (1, 1);
      Over (Greatest, { level = 1; walk = 1; steps = [| Becomes 3 |]; value = 3 }) ];
  (* what goes over them again and needs the first answer comes later *)
  is [ {|{"$let": {"vars": {"most": {"$max": {"$map": {"input": "$l", "in": "$$this.p"}}}},
                  "in": {"$size": {"$filter": {"input": "$l", "cond": {"$eq": ["$$this.p", "$$most"]}}}}}}|} ]
    ~fields:[ "l" ] ~levels:[ elements_of 0 [ "p" ] ] ~results:[ 7 ]
    [ Field (0, 0); Field (1, -1); Field (1, 0); Over (Greatest, { level = 1; walk = 1; steps = [| Becomes 2 |]; value = 2 }); Outer (1, 3); Call (Equal, [| 2; 4 |]);
      Over (Size, { level = 1; walk = 2; steps = [| Passes 5 |]; value = 1 }); Call (After, [| 3; 6 |]) ]

let%test_unit "elements that are not always needed are gone through for themselves" =
  is [ {|{"$cond": ["$f", {"$size": {"$filter": {"input": "$l", "cond": "$$this.a"}}}, {"$size": {"$filter": {"input": "$l", "cond": "$$this.b"}}}]}|} ]
    ~fields:[ "f"; "l" ] ~levels:[ elements_of 1 [ "a" ]; elements_of 1 [ "b" ] ] ~results:[ 8 ]
    [ Field (0, 0); Field (0, 1); Field (1, -1); Field (1, 0); Over (Size, { level = 1; walk = 1; steps = [| Passes 3 |]; value = 2 }); Field (2, -1); Field (2, 0);
      Over (Size, { level = 2; walk = 1; steps = [| Passes 6 |]; value = 5 }); Call (Choose, [| 0; 4; 7 |]) ]

let%test_unit "a path through an array of documents makes no array" =
  is [ {|{"$sum": "$items.p"}|} ] ~fields:[ "items.p"; "items" ] ~levels:[ elements_of ~loose:true 0 []; elements_of 3 [ "p" ] ] ~results:[ 7 ]
    [ Field (0, 0); Field (1, -1); Over (Sum, { level = 1; walk = 1; steps = [||]; value = 1 }); Field (0, 1); Field (2, 0);
      Over (Sum, { level = 2; walk = 1; steps = [||]; value = 4 }); Call (Is_array, [| 3 |]); Call (Choose, [| 6; 5; 2 |]) ]

let%test_unit "turns" =
  is [ {|{"$reduce": {"input": "$items", "initialValue": 0, "in": {"$add": ["$$value", {"$multiply": ["$$this.p", "$$this.q"]}]}}}|} ]
    ~fields:[ "items" ] ~levels:[ elements_of 0 [ "p"; "q" ]; { above = 0; rows = Turns_over 1; paths = [||] } ] ~results:[ 9 ]
    [ Field (0, 0); Field (1, -1); int 0; So_far 2; Field (1, 0); Field (1, 1); Call (Multiply, [| 4; 5 |]); Outer (2, 6); Call (Add, [| 3; 7 |]);
      Reduce { over = { level = 1; walk = 1; steps = [||]; value = 1 }; turns = 2; first = 2; next = 8 } ]

let%test_unit "what is too large is left to OCaml, and nothing of it stays" =
  let rec nested n = if n = 0 then {|"$a"|} else Printf.sprintf {|{"$abs": %s}|} (nested (n - 1)) in
  let all = String.concat ", " (List.init 3000 (fun n -> Printf.sprintf {|{"$multiply": ["$b", %d]}|} (n + 2))) in
  is [ nested 90 ] ~fields:[ "a" ] ~results:[ 90 ] (Field (0, 0) :: List.init 90 (fun n -> Call (Abs, [| n |])));
  is [ nested 150; {|"$c"|}; Printf.sprintf {|{"$add": [%s]}|} all; {|{"$abs": "$c"}|} ] ~fields:[ "c" ] ~levels:[] ~results:[ -1; 0; -1; 1 ] [ Field (0, 0); Call (Abs, [| 0 |]) ]

(* each of them is used twice by the next one *)
let%test_unit "what is written small and means much" =
  let rec twice n = if n = 0 then {|"$l"|} else Printf.sprintf {|{"$map": {"input": %s, "as": "v%d", "in": {"$add": ["$$v%d", {"$size": %s}]}}}|} (twice (n - 1)) n n (twice (n - 1)) in
  let formula, _ = Option.get (compiled [ expression (twice 9) ]) in
  Hunt_unit.check "few nodes, or none" (Array.length formula.nodes <= 2000)

(* ---- stages before it ---------------------------------------------------------------------------------------------------- *)
let%fixture front stages =
  let group = Bson.doc [ ("$group", Bson.doc [ ("_id", Bson.Null) ]) ] in
  let of_json json = Ejson.of_string json in
  let front, _, _ = Option.get (Aggregate.grouping (Aggregate.compile (List.map of_json stages @ [ group ]))) in
  front

let%fixture yes () = Constant (Codec.encode (Bson.doc [ ("", Bool true) ]))

let%test_unit "what a stage makes is computed where it is needed" =
  let front = front [ {|{"$set": {"x": {"$multiply": ["$a", "$b"]}, "y": "$c"}}|} ] in
  is ~front [ {|"$x"|}; {|{"$add": ["$x", "$y"]}|} ] ~fields:[ "a"; "b"; "c" ] ~results:[ 2; 4 ]
    [ Field (0, 0); Field (0, 1); Call (Multiply, [| 0; 1 |]); Field (0, 2); Call (Add, [| 2; 3 |]) ];
  (* it can fail, and then nobody may be left out who would not hear of it *)
  is ~front ~gates:1 [ {|"$y"|} ] ~fields:[ "a"; "b"; "c" ] ~results:[ 5; 3 ]
    [ Field (0, 0); Field (0, 1); Call (Multiply, [| 0; 1 |]); Field (0, 2); yes (); Call (After, [| 2; 4 |]) ];
  is ~front ~is_told:(fun k -> k = 1) ~gates:1 [ {|"$x"|}; {|"$y"|} ] ~fields:[ "a"; "b"; "c" ] ~results:[ 5; 2; 3 ]
    [ Field (0, 0); Field (0, 1); Call (Multiply, [| 0; 1 |]); Field (0, 2); yes (); Call (After, [| 2; 4 |]) ]

let%fixture nothing = Constant ""

let%test_unit "what a stage only moves is no work" =
  is ~front:(front [ {|{"$project": {"a": 1, "o.p": 1, "x": "$b.c"}}|} ]) [ {|"$a.b"|}; {|"$x.d"|}; {|"$b"|}; {|"$_id"|} ]
    ~fields:[ "b.c"; "a.b"; "_id" ] ~results:[ 1; 2; 3; 4 ]
    [ Field (0, 0); Field (0, 1); Along (path "d", 0); nothing; Field (0, 2) ];
  is ~front:(front [ {|{"$replaceRoot": {"newRoot": {"p": "$a", "q": {"r": "$b"}}}}|} ]) [ {|"$q.r"|}; {|"$p"|}; {|"$a"|} ]
    ~fields:[ "a"; "b" ] ~results:[ 1; 0; 2 ]
    [ Field (0, 0); Field (0, 1); nothing ];
  is ~front:(front [ {|{"$unset": "a"}|} ]) [ {|"$a"|}; {|"$b"|} ] ~fields:[ "b" ] ~results:[ 0; 1 ] [ nothing; Field (0, 0) ]

let%test_unit "a condition is a gate, behind all that can fail before it" =
  let ask = {|{"$match": {"$expr": {"$gt": ["$x", "$a"]}}}|} in
  is ~front:(front [ {|{"$set": {"x": "$b"}}|}; ask ]) ~gates:1 [ {|"$c"|} ] ~fields:[ "b"; "a"; "c" ] ~results:[ 2; 3 ]
    [ Field (0, 0); Field (0, 1); Call (More, [| 0; 1 |]); Field (0, 2) ];
  is ~front:(front [ {|{"$set": {"x": "$b", "y": {"$abs": "$c"}}}|}; ask; {|{"$match": {"$expr": "$y"}}|} ])
    ~gates:1 [] ~fields:[ "b"; "c"; "a" ] ~results:[ 6 ]
    [ Field (0, 0); Field (0, 1); Call (Abs, [| 1 |]); Field (0, 2); Call (More, [| 0; 3 |]); Call (Both, [| 4; 2 |]); Call (After, [| 2; 5 |]) ]

(* Where each condition begins, at which path, and with what: a field of the documents, or something made. *)
let%test_unit "the condition of a selector goes along its own path" =
  let ask stages expected =
    let formula, paths = Option.get (compiled ~front:(front stages) []) in
    let one = function
      | Meets { test = At { path; _ }; asked; value } ->
        let begins = match asked with The_field -> "field" | The_value -> "value" | In_the_value -> "in" in
        Some (Printf.sprintf "%s %s %s" begins (Path.to_string path) (match formula.nodes.(value) with Field (_, n) -> List.nth paths n | _ -> "made"))
      | _ -> None
    in
    Hunt_unit.check_eq (String.concat ", " stages) ~show:(String.concat ", ") ~expected ~got:(List.filter_map one (Array.to_list formula.nodes))
  in
  ask [ {|{"$set": {"x": {"$abs": "$a"}}}|}; {|{"$match": {"x": {"$gt": 5}}}|} ] [ "value x made" ];
  (* it is only somewhere else *)
  ask [ {|{"$set": {"x": "$a"}}|}; {|{"$match": {"x": 5}}|} ] [ "field a a" ];
  ask [ {|{"$set": {"x": "$a"}}|}; {|{"$match": {"x.0.b": 5}}|} ] [ "field a.0.b a.0.b" ];
  ask [ {|{"$replaceRoot": {"newRoot": "$a.b"}}|}; {|{"$match": {"c.0": 5}}|} ] [ "field a.b.c.0 a.b.c.0" ];
  ask [ {|{"$set": {"x": "$$ROOT"}}|}; {|{"$match": {"x.a.b": 5}}|} ] [ "field a.b a.b" ];
  (* an expression makes an array of all that is at such a path, and the condition goes on in that *)
  ask [ {|{"$set": {"x": "$a.b"}}|}; {|{"$match": {"x.c": 5}}|} ] [ "in c a.b" ];
  (* what is not there needs no condition *)
  ask [ {|{"$replaceRoot": {"newRoot": {"p": "$a", "q": {"r": {"$abs": "$b"}}}}}|}; {|{"$match": {"p.c": 5, "q.r": 6, "q.s": 7, "a": 8}}|} ]
    [ "field a.c a.c"; "value q.r made" ];
  (* beside what is made all is as it was, also in an array *)
  ask [ {|{"$set": {"o.p": {"$abs": "$a"}}}|}; {|{"$match": {"$or": [{"o.q": 5}, {"o.p": 6}, {"b": 7}]}}|} ] [ "field o.q o.q"; "value o.p made"; "field b b" ];
  ask [ {|{"$project": {"o.q": 1}}|}; {|{"$match": {"$or": [{"o.q.c": 5}, {"o.p": 6}, {"b": 7}]}}|} ] [ "field o.q.c o.q.c" ]

let%test_unit "what C does not know of a selector is not asked there" =
  let is_known ask = Option.is_some (compiled ~front:(front [ {|{"$set": {"x": {"$abs": "$a"}}}|}; ask ]) []) in
  List.iter (fun ask -> Hunt_unit.check ask (is_known ask))
    [ {|{"$match": {"x": {"$regex": "^a"}}}|}; {|{"$match": {"x": {"$in": [1, null, {"$regularExpression": {"pattern": "abc", "options": "i"}}]}}}|};
      {|{"$match": {"x": {"$elemMatch": {"a": {"$gt": 5}, "b": {"$exists": false}}}}}|}; {|{"$match": {"x": {"$not": {"$size": 3}}}}|} ];
  List.iter (fun ask -> Hunt_unit.check ask (not (is_known ask)))
    [ {|{"$match": {"x": {"$regex": "a.*b"}}}|}; {|{"$match": {"x": {"$in": [1, {"$regularExpression": {"pattern": "a|b", "options": ""}}]}}}|};
      {|{"$match": {"x": {"$mod": [2, 0]}}}|}; {|{"$match": {"$or": [{"x": 5}, {"x": {"$bitsAllSet": 3}}]}}|};
      {|{"$match": {"x": {"$elemMatch": {"a": {"$not": {"$mod": [2, 0]}}}}}}|}; {|{"$match": {"$jsonSchema": {"required": ["x"]}}}|} ]

let%test_unit "with one stage that only OCaml knows there is no formula" =
  let is_known stage = Option.is_some (compiled ~front:(front [ stage ]) [ expression {|"$x"|} ]) in
  Hunt_unit.check "this one is known" (is_known {|{"$set": {"x": {"$abs": "$a"}}}|});
  Hunt_unit.check "the parts of a date" (not (is_known {|{"$set": {"x": {"$dateToParts": {"date": "$a"}}}}|}));
  Hunt_unit.check "whoever asks for it" (not (is_known {|{"$set": {"y": {"$mergeObjects": ["$a", "$b"]}}}|}))

let reads_only_fields t =
  let is_enough = function
    | Unknown | Field (0, -1) | Place _ | So_far _ | Outer _ | Over _ | Reduce _ -> false
    | Seldom | Constant _ | Field _ | Along _ | Object _ | Call _ | Meets _ -> true
  in
  Array.for_all (fun n -> n >= 0) t.results && Array.for_all is_enough t.nodes
