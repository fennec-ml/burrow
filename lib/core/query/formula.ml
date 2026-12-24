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

type step = Passes of int | Becomes of int
type over = { level : int; walk : int; steps : step array; value : int }

type node =
  | Unknown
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

type rows = Documents | Elements_of of { input : int; loose : bool } | Turns_over of int
type level = { above : int; rows : rows; paths : Path.t array }
type t = { nodes : node array; levels : level array; results : int array }

(* ---- limits -------------------------------------------------------------------------------------------- *)

(* Whoever computes a node calls itself for what that needs, and can have a small stack. What is larger than this is left to OCaml, which computes it as well,
   only not as fast. *)
let deepest = 100
let longest = 100
let most_nodes = 2000

(* The work of one expression, which can stand in an aggregation that has little to do. *)
let most_looks = 10_000

exception Too_large

(* ---- what grows ------------------------------------------------------------------------------------------ *)

(* What a row has at a path. It gets a number when all is known, for only then it is certain who needs it. *)
type it = At of Path.t | Is of node

(* A node with its number, the level that it belongs to, and which walk over each of the levels that have to be gone through before. *)
type made = { number : int; it : it; level : int; walks : (int * int) list; fails : bool  (* or can, for some rows *); hash : int }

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

let is_unknown made = match made.it with Is Unknown -> true | _ -> false
let mix hash n = (31 * hash) + n

(* Names are short, and nobody else is to be called for them. *)
let rec hash_of_path hash (path : Path.t) =
  let hash = ref (mix hash 0) in
  for i = 0 to String.length path.name - 1 do hash := mix !hash (Char.code path.name.[i]) done;
  match path.rest with None -> !hash | Some rest -> hash_of_path !hash rest

let hash_of level = function
  | At path -> hash_of_path level path
  | Is (Call (_, parts) | Object (_, parts)) -> Array.fold_left mix level parts
  | Is node -> Hashtbl.hash node

let is_same a b = match (a, b) with At a, At b -> Path.compare a b = 0 | Is a, Is b -> a = b | At _, Is _ | Is _, At _ -> false

let add b ?(walks = []) ?(fails = false) level it =
  look b;
  let hash = hash_of level it in
  let place = hash land (Array.length b.known - 1) in
  let rec find = function
    | made :: others -> if made.hash = hash && made.level = level && is_same made.it it then made else find others
    | [] ->
      if b.count = most_nodes then raise_notrace Too_large;
      let made = { number = b.count; it; level; walks; fails; hash } in
      b.count <- b.count + 1;
      b.nodes <- made :: b.nodes;
      b.known.(place) <- made :: b.known.(place);
      made
  in
  find b.known.(place)

let unknown b = add b anywhere (Is Unknown) ~fails:true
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
    add b level ~walks:made.walks ~fails:made.fails (Is (Outer (level, made.number)))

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
  let numbers = numbers_of (fun part -> (raised b level part).number) parts in
  add b level ~walks:(walks_of parts) ~fails:(fails || List.exists (fun part -> part.fails) parts) (Is (make numbers))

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
    add b above ~walks:(later walks [ (l.level, walk) ]) ~fails:true (Is (make over))

(* Who gives one of them as it is has to say null, and to all others both are the same. *)
let gathered b operator l =
  let l = match operator with First | Last -> l | _ -> { l with value = l.bare } in
  over b l [] (fun over -> Over (operator, over))

(* ---- terms ------------------------------------------------------------------------------------------------------ *)

type env = { slots : (int * made) list; reason : int; depth : int }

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

let path_of names = if List.compare_length_with names longest > 0 then raise_notrace Too_large else Path.of_names names
let rec names_in (path : Path.t) = path.name :: Option.fold ~none:[] ~some:names_in path.rest

let parts_of : form -> Term.t list = function
  | Other | Always _ | Root | Cell _ | Slot _ -> []
  | Along (_, t) -> [ t ]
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
  if env.depth = deepest then raise_notrace Too_large;
  let env = { env with depth = env.depth + 1 } in
  match t with
  | Constant v | Computed { form = Always v; _ } -> constant b v
  | Computed { form = Along (names, Computed { form = Root; _ }); _ } -> field b 0 (path_of names)
  | t when is_fixed b t -> ( match value nowhere t with v -> constant b v | exception Refused.Refused _ -> unknown b)
  | Computed { form; _ } -> (
    match form with
    | Root -> add b 0 (Is (Field (0, -1)))
    | Slot n -> List.assoc n env.slots
    | Along (names, t) -> along b names (node b env t)
    | Object fields ->
      let parts = List.map (fun (_, t) -> node b env t) fields in
      if List.exists is_unknown parts then unknown b else of_parts b parts (fun parts -> Object (Array.of_list (List.map fst fields), parts))
    | Elements l -> call b Array_of (List.map (node b env) l)
    | Let (vars, body) -> let_ b env vars body
    | Loop _ -> ( match list b env ~above:(level_in b env t) t with Some l -> gathered b Array_of l | None -> reduce b env t)
    | Operator (op, l) -> ( match operator_of op with Some op -> operator b env op l | None -> unknown b)
    | Other | Always _ | Cell _ | Named _ -> unknown b)

(* A path in a field is another field. But with two names behind it there can be an array between them, and what comes then depends on where one begins. *)
and along b names made =
  match made.it with
  | Is Unknown -> made
  | Is (Field (level, _)) -> field b level (path_of names)
  | At { name; rest = None; _ } -> field b made.level (path_of (name :: names))
  | _ -> of_parts b [ made ] (fun parts -> Along (path_of names, parts.(0)))

(* All variables are computed, whether the rest needs them or not. *)
and let_ b env vars body =
  let vars = List.map (fun (slot, t) -> (slot, node b env t)) vars in
  let body = node b { env with slots = List.rev_append vars env.slots } body in
  match List.filter (fun made -> made.fails) (List.map snd vars) with [] -> body | vars -> call b After (vars @ [ body ])

and operator b env (op : operator) (l : Term.t list) =
  let lazily = List.map (fun t -> node b (apart b env) t) in
  match (op, l) with
  | (Both | Either | First_there), first :: others -> let first = node b env first in call b op (first :: lazily others)
  | Choose, first :: others ->
    let first = node b env first in
    let others = lazily others in
    (* it fails if no test holds and there is nothing for that *)
    call b op ((first :: others) @ if List.length l land 1 = 0 then [ unknown b ] else [])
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
  if env.depth = deepest then raise_notrace Too_large;
  let env = { env with depth = env.depth + 1 } in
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
  | Unknown | Constant _ | Field _ | Place _ | So_far _ -> ()
  | Outer (_, n) | Along (_, n) -> node n
  | Object (_, parts) | Call (_, parts) -> Array.iter node parts
  | Over (_, o) -> over o
  | Reduce { over = o; turns; first; next } -> over o; level turns; node first; node next

(* Many nodes were only on the way to others, and their fields and levels are not needed either. Those that are get the numbers that they have then. *)
let finish b ~field results : t =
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
    | Is ((Unknown | Constant _) as node) -> node
    | Is (Field (level, k)) -> Field (levels.(level), k)
    | Is (Place level) -> Place levels.(level)
    | Is (So_far level) -> So_far levels.(level)
    | Is (Outer (level, n)) -> Outer (levels.(level), nodes.(n))
    | Is (Along (path, n)) -> Along (path, nodes.(n))
    | Is (Object (names, parts)) -> Object (names, all parts)
    | Is (Call (op, parts)) -> Call (op, all parts)
    | Is (Over (op, o)) -> Over (op, over o)
    | Is (Reduce { over = o; turns; first; next }) -> Reduce { over = over o; turns = levels.(turns); first = nodes.(first); next = nodes.(next) }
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
    results = Array.of_list (List.map (Option.fold ~none:(-1) ~some:(fun made -> nodes.(made.number))) results) }

let begin_ () =
  let documents = { above = -1; rows = Documents; input = None; reason = 0 } in
  { nodes = []; count = 0; known = Array.make 32 []; levels = [| documents |]; n_levels = 1; reasons = 0; looks = 0 }

(* Of an expression that is too large nothing stays, and the others are what they would be without it. *)
let one b e =
  let { nodes; count; levels; n_levels; _ } = b in
  b.looks <- 0;
  match node b { slots = []; reason = 0; depth = 0 } (Expr.term e) with
  | made -> if is_unknown made then None else Some made
  | exception Too_large ->
    b.nodes <- nodes;
    b.count <- count;
    Array.iteri (fun i l -> b.known.(i) <- List.filter (fun made -> made.number < count) l) b.known;
    b.levels <- levels;
    b.n_levels <- n_levels;
    None

let compile ~field exprs = let b = begin_ () in let results = List.map (one b) exprs in finish b ~field results
