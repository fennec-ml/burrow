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

(* The elements of one array can be gone through for several reasons, all at once if they are wanted for the same rows. Of two parts of which one is not always
   needed that is not said: those have different numbers here. *)
type growing = { above : int; rows : rows; reason : int; paths : Path.t Dynarray.t }

type building = {
  nodes : node Dynarray.t;
  places : int Dynarray.t;  (* the level of each *)
  walks : (int * int) list Dynarray.t;  (* and of a level that has to be gone through before, which walk *)
  numbers : (node, int) Hashtbl.t;
  levels : growing Dynarray.t;
  mutable reasons : int;
  mutable looks : int;
}

(* What is constant is so for the rows of all levels. *)
let anywhere = -1

let look b =
  b.looks <- b.looks + 1;
  if b.looks > most_looks then raise_notrace Too_large

let level_of b n = Dynarray.get b.places n
let walks_of b n = Dynarray.get b.walks n
let is_unknown b n = Dynarray.get b.nodes n = Unknown
let path_at b level k = Dynarray.get (Dynarray.get b.levels level).paths k

let add b ?(walks = []) level node =
  look b;
  match Hashtbl.find_opt b.numbers node with
  | Some n -> n
  | None ->
    let n = Dynarray.length b.nodes in
    if n = most_nodes then raise_notrace Too_large;
    Hashtbl.add b.numbers node n;
    Dynarray.add_last b.nodes node;
    Dynarray.add_last b.places level;
    Dynarray.add_last b.walks walks;
    n

let unknown b = add b anywhere Unknown

let constant b v =
  if v == missing then add b anywhere (Constant "")
  else
    match Codec.encode (Document [ ("", v) ]) with
    (* behind the size there are the type, the name, which is a zero, and the value, and then the zero of the document *)
    | s -> add b anywhere (Constant (String.sub s 4 1 ^ String.sub s 6 (String.length s - 7)))
    | exception Refused.Refused _ -> unknown b

let field b level path =
  let paths = (Dynarray.get b.levels level).paths in
  let rec number k =
    look b;
    if k = Dynarray.length paths then Dynarray.add_last paths path;
    if Dynarray.get paths k = path then k else number (k + 1)
  in
  add b level (Field (level, number 0))

(* What a row of this level has of a node: that which the row has where it belongs to. *)
let rec raised b level n =
  let own = level_of b n in
  if own = level || own = anywhere then n
  else
    let { above; rows; _ } = Dynarray.get b.levels level in
    let n = if rows = Turns_over own then n else raised b above n in
    add b level ~walks:(walks_of b n) (Outer (level, n))

let later all others =
  let add all (level, walk) = if walk > Option.value ~default:0 (List.assoc_opt level all) then (level, walk) :: List.remove_assoc level all else all in
  List.fold_left add all others

let walks_of_all b = List.fold_left (fun all n -> later all (walks_of b n)) []

(* Each level is inside of those before it, as far as it has to do with them. *)
let innermost b = List.fold_left (fun level n -> Int.max level (level_of b n)) 0

(* Whether what every row needs is unknown. *)
let is_hopeless b operator parts =
  let last = List.length parts - 1 in
  match (operator, parts) with
  | (Both | Either | First_there), first :: _ -> is_unknown b first
  | Choose, first :: _ -> is_unknown b first || List.for_all (is_unknown b) (List.filteri (fun i _ -> i land 1 = 1 || i = last) parts)
  | _ -> List.exists (is_unknown b) parts

let made b parts make =
  let level = innermost b parts in
  add b level ~walks:(walks_of_all b parts) (make (List.map (raised b level) parts))

let call b operator parts = if is_hopeless b operator parts then unknown b else made b parts (fun parts -> Call (operator, Array.of_list parts))

(* ---- lists -------------------------------------------------------------------------------------------------- *)

(* An array that nobody has made: the elements of another one that pass some tests, or what is computed for each. [bare] is the same as the value, but there can be
   nothing where that is null. *)
type list_ = { level : int; steps : step list; value : int; bare : int }

let node_of = function Passes n | Becomes n -> n

let elements b ~above ~reason ?(loose = false) input =
  let rows = Elements_of { input = raised b above input; loose } in
  let rec find level =
    look b;
    if level = Dynarray.length b.levels then Dynarray.add_last b.levels { above; rows; reason; paths = Dynarray.create () };
    let l = Dynarray.get b.levels level in
    if l.above = above && l.rows = rows && l.reason = reason then level else find (level + 1)
  in
  let level = find 0 in
  let value = add b level (Field (level, -1)) in
  { level; steps = []; value; bare = value }

(* What it needs that is found out by going over the same level has to be known before. *)
let over b l others make =
  let at = raised b l.level in
  let steps = List.map (function Passes n -> Passes (at n) | Becomes n -> Becomes (at n)) l.steps and value = at l.value in
  let { above; rows; _ } = Dynarray.get b.levels l.level in
  let input = match rows with Elements_of { input; _ } -> [ input ] | _ -> [] in
  let parts = input @ (value :: List.map node_of steps) @ others in
  if List.exists (is_unknown b) parts then unknown b
  else
    let walks = walks_of_all b parts in
    let walk = 1 + Option.value ~default:0 (List.assoc_opt l.level walks) in
    add b above ~walks:(later walks [ (l.level, walk) ]) (make { level = l.level; walk; steps = Array.of_list steps; value })

(* Who gives one of them as it is has to say null, and to all others both are the same. *)
let gathered b operator l =
  let l = match operator with First | Last -> l | _ -> { l with value = l.bare } in
  over b l [] (fun over -> Over (operator, over))

(* ---- terms ------------------------------------------------------------------------------------------------------ *)

type env = { slots : (int * int) list; reason : int; depth : int }

let apart b env =
  b.reasons <- b.reasons + 1;
  { env with reason = b.reasons }

let operators =
  Hashtbl.of_seq
    (List.to_seq
       [ ("$add", Add); ("$subtract", Subtract); ("$multiply", Multiply); ("$divide", Divide); ("$mod", Mod); ("$abs", Abs); ("$ceil", Ceil);
         ("$floor", Floor); ("$round", Round); ("$trunc", Trunc); ("$sqrt", Sqrt); ("$exp", Exp); ("$ln", Ln); ("$log10", Log10); ("$log", Log);
         ("$pow", Pow); ("$sigmoid", Sigmoid); ("$sin", Sin); ("$cos", Cos); ("$tan", Tan); ("$asin", Asin); ("$acos", Acos); ("$atan", Atan);
         ("$atan2", Atan2); ("$sinh", Sinh); ("$cosh", Cosh); ("$tanh", Tanh); ("$asinh", Asinh); ("$acosh", Acosh); ("$atanh", Atanh);
         ("$degreesToRadians", To_radians); ("$radiansToDegrees", To_degrees); ("$eq", Equal); ("$ne", Different); ("$lt", Less); ("$lte", At_most);
         ("$gt", More); ("$gte", At_least); ("$cmp", Compare); ("$and", Both); ("$or", Either); ("$not", Not); ("$cond", Choose); ("$switch", Choose);
         ("$ifNull", First_there); ("$type", Type_of); ("$isNumber", Is_number); ("$isArray", Is_array); ("$bsonSize", Size_in_bytes);
         ("$getField", Field_of); ("$size", Size); ("$arrayElemAt", Element_at); ("$first", First); ("$last", Last); ("$in", Is_among);
         ("$anyElementTrue", Any); ("$allElementsTrue", Every); ("$sum", Sum); ("$avg", Average); ("$min", Least); ("$max", Greatest);
         ("$stdDevPop", Deviation_of_all); ("$stdDevSamp", Deviation_of_some) ])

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
  | Computed { form = Slot n; _ } -> Option.fold ~none:0 ~some:(fun n -> Int.max 0 (level_of b n)) (List.assoc_opt n env.slots)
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
  | Computed { form; _ } -> List.for_all (is_fixed b) (parts_of form)

let rec can_fail b n =
  look b;
  match Dynarray.get b.nodes n with
  | Constant _ | Field _ | Place _ | So_far _ -> false
  | Outer (_, n) -> can_fail b n
  | _ -> true

let rec node b env (t : Term.t) =
  look b;
  if env.depth = deepest then raise_notrace Too_large;
  let env = { env with depth = env.depth + 1 } in
  match t with
  | Constant v | Computed { form = Always v; _ } -> constant b v
  | t when is_fixed b t -> ( match value nowhere t with v -> constant b v | exception Refused.Refused _ -> unknown b)
  | Computed { form; _ } -> (
    match form with
    | Root -> add b 0 (Field (0, -1))
    | Slot n -> List.assoc n env.slots
    | Along (names, t) -> along b names (node b env t)
    | Object fields ->
      let parts = List.map (fun (_, t) -> node b env t) fields in
      if List.exists (is_unknown b) parts then unknown b
      else made b parts (fun parts -> Object (Array.of_list (List.map fst fields), Array.of_list parts))
    | Elements l -> call b Array_of (List.map (node b env) l)
    | Let (vars, body) -> let_ b env vars body
    | Loop _ -> ( match list b env ~above:(level_in b env t) t with Some l -> gathered b Array_of l | None -> reduce b env t)
    | Operator (op, l) -> ( match Hashtbl.find_opt operators op with Some op -> operator b env op l | None -> unknown b)
    | Other | Always _ | Cell _ | Named _ -> unknown b)

(* A path in a field is another field. But with two names behind it there can be an array between them, and what comes then depends on where one begins. *)
and along b names n =
  match Dynarray.get b.nodes n with
  | Unknown -> n
  | Field (level, -1) -> field b level (path_of names)
  | Field (level, k) when (path_at b level k).rest = None -> field b level (path_of ((path_at b level k).name :: names))
  | _ -> made b [ n ] (fun parts -> Along (path_of names, List.hd parts))

(* All variables are computed, whether the rest needs them or not. *)
and let_ b env vars body =
  let vars = List.map (fun (slot, t) -> (slot, node b env t)) vars in
  let body = node b { env with slots = List.rev_append vars env.slots } body in
  match List.filter (can_fail b) (List.map snd vars) with [] -> body | vars -> call b After (vars @ [ body ])

and operator b env (op : operator) (l : Term.t list) =
  let lazily = List.map (fun t -> node b (apart b env) t) in
  match (op, l) with
  | (Both | Either | First_there), first :: others -> let first = node b env first in call b op (first :: lazily others)
  | Choose, first :: others ->
    let first = node b env first in
    let others = lazily others in
    (* it fails if no test holds and there is nothing for that *)
    call b op ((first :: others) @ if List.length l land 1 = 0 then [ unknown b ] else [])
  | Field_of, [ name; input ] -> field_of b (node b env name) (node b env input)
  | Element_at, [ t; Constant (Int ((0 | -1) as i)) ] -> operator b env (if i = 0 then First else Last) [ t ]
  | (Sum | Average | Least | Greatest | Deviation_of_all | Deviation_of_some), [ t ] -> fold b env op t
  | (Size | First | Last), [ t ] -> ( match list b env ~above:(level_in b env t) t with Some l -> gathered b op l | None -> call b op [ node b env t ])
  | (Any | Every), [ t ] -> (
    match list b env ~above:(level_in b env t) t with
    | Some l -> gathered b op l
    | None -> let n = node b env t in gathered b op (elements b ~above:(innermost b [ n ]) ~reason:env.reason n))
  | _ -> call b op (List.map (node b env) l)

and field_of b name input =
  match (Dynarray.get b.nodes name, Dynarray.get b.nodes input) with
  | Constant s, Field (level, -1) when level = 0 && String.length s > 5 && s.[0] = '\002' && not (String.contains (String.sub s 5 (String.length s - 6)) '\000') ->
    field b level (Path.of_names [ String.sub s 5 (String.length s - 6) ])
  | _ -> call b Field_of [ name; input ]

(* A single argument is an array with all that is wanted, or the only one that is. A path can go through an array of documents: then those are gone through,
   and nobody makes another array of what they have there. *)
and fold b env op t =
  match list b env ~above:(level_in b env t) t with
  | Some l -> gathered b op l
  | None -> (
    let n = node b env t in
    let above = innermost b [ n ] in
    let elements = elements b ~above ~reason:env.reason in
    let whole = gathered b op (elements ~loose:true n) in
    let rec ways before = function
      | name :: (_ :: _ as behind) ->
        let before = before @ [ name ] in
        let there = field b above (path_of before) in
        let l = elements there in
        let each = gathered b op { l with bare = field b l.level (path_of behind) } in
        call b Is_array [ there ] :: each :: ways before behind
      | _ -> [ whole ]
    in
    match Dynarray.get b.nodes n with
    | Field (_, k) when k >= 0 -> ( match ways [] (names_in (path_at b above k)) with [ n ] -> n | parts -> call b Choose parts)
    | _ -> whole)

(* ---- loops ---- *)

and list b env ~above (t : Term.t) =
  match t with
  | Computed { form = Loop ("$map", slot, [ input; body ]); _ } ->
    let l, env = within b env ~above slot ~place:(slot + 1) input body in
    let bare = node b env body in
    Some { l with steps = l.steps @ [ Becomes bare ]; value = call b First_there [ bare; constant b Null ]; bare }
  | Computed { form = Loop ("$filter", slot, [ input; test; Constant Null ]); _ } ->
    let l, env = within b env ~above slot ~place:(slot + 1) input test in
    Some { l with steps = l.steps @ [ Passes (node b env test) ] }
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
    | Some l -> if List.exists (function Passes _ -> true | Becomes _ -> false) l.steps && names_slot b place body then elements (gathered b Array_of l) else l
  in
  (l, { env with slots = (slot, l.value) :: (place, add b l.level (Place l.level)) :: env.slots })

and reduce b env (t : Term.t) =
  match t with
  | Computed { form = Loop ("$reduce", slot, [ input; body; first ]); _ } ->
    let above = level_in b env t in
    let l, inner = within b env ~above slot ~place:(slot + 2) input body in
    let first = raised b above (node b env first) in
    let turns = Dynarray.length b.levels in
    Dynarray.add_last b.levels { above; rows = Turns_over l.level; reason = 0; paths = Dynarray.create () };
    let next = raised b turns (node b { inner with slots = (slot + 1, add b turns (So_far turns)) :: inner.slots } body) in
    over b l [ first; next ] (fun over -> Reduce { over; turns; first; next })
  | _ -> unknown b

(* ---- the whole ---------------------------------------------------------------------------------------------------- *)

let parts_of_node b =
  let of_over (o : over) =
    let input = match (Dynarray.get b.levels o.level).rows with Elements_of { input; _ } -> [ input ] | Documents | Turns_over _ -> [] in
    (o.value :: input) @ List.map node_of (Array.to_list o.steps)
  in
  function
  | Unknown | Constant _ | Field _ | Place _ | So_far _ -> []
  | Outer (_, n) | Along (_, n) -> [ n ]
  | Object (_, parts) | Call (_, parts) -> Array.to_list parts
  | Over (_, o) -> of_over o
  | Reduce { over; first; next; _ } -> first :: next :: of_over over

(* the numbers that those have who stay *)
let numbered stays =
  let next = ref (-1) in
  Array.map (fun stays -> if stays then (incr next; !next) else -1) stays

let only stays l = List.filteri (fun i _ -> stays.(i)) (Dynarray.to_list l)

(* Many nodes were only on the way to others, and their fields and levels are not needed either. *)
let finish b ~field results : t =
  let needed = Array.make (Dynarray.length b.nodes) false and in_use = Array.make (Dynarray.length b.levels) false in
  in_use.(0) <- true;
  List.iter (fun n -> if n >= 0 then needed.(n) <- true) results;
  for n = Array.length needed - 1 downto 0 do
    if needed.(n) then begin
      let node = Dynarray.get b.nodes n in
      List.iter (fun n -> needed.(n) <- true) (parts_of_node b node);
      if level_of b n >= 0 then in_use.(level_of b n) <- true;
      match node with
      | Over (_, o) -> in_use.(o.level) <- true
      | Reduce { over; turns; _ } -> in_use.(over.level) <- true; in_use.(turns) <- true
      | _ -> ()
    end
  done;
  let nodes = numbered needed and levels = numbered in_use in
  let paths = Array.map (fun _ -> Dynarray.create ()) in_use in
  let field_of level k =
    if k < 0 then k
    else
      let path = path_at b level k in
      if level = 0 then field path else (Dynarray.add_last paths.(level) path; Dynarray.length paths.(level) - 1)
  in
  let over (o : over) =
    let step = function Passes n -> Passes nodes.(n) | Becomes n -> Becomes nodes.(n) in
    { o with level = levels.(o.level); steps = Array.map step o.steps; value = nodes.(o.value) }
  in
  let all = Array.map (fun n -> nodes.(n)) in
  let node = function
    | (Unknown | Constant _) as node -> node
    | Field (level, k) -> Field (levels.(level), field_of level k)
    | Place level -> Place levels.(level)
    | So_far level -> So_far levels.(level)
    | Outer (level, n) -> Outer (levels.(level), nodes.(n))
    | Along (path, n) -> Along (path, nodes.(n))
    | Object (names, parts) -> Object (names, all parts)
    | Call (op, parts) -> Call (op, all parts)
    | Over (op, o) -> Over (op, over o)
    | Reduce { over = o; turns; first; next } -> Reduce { over = over o; turns = levels.(turns); first = nodes.(first); next = nodes.(next) }
  in
  let made = Array.of_list (List.map node (only needed b.nodes)) in
  let level i ({ above; rows; _ } : growing) : level option =
    let rows =
      match rows with
      | Documents -> Documents
      | Elements_of { input; loose } -> Elements_of { input = nodes.(input); loose }
      | Turns_over level -> Turns_over levels.(level)
    in
    if in_use.(i) then Some { above = (if i = 0 then -1 else levels.(above)); rows; paths = Dynarray.to_array paths.(i) } else None
  in
  { nodes = made;
    levels = Array.of_list (List.filter_map Fun.id (List.mapi level (Dynarray.to_list b.levels)));
    results = Array.of_list (List.map (fun n -> if n < 0 then n else nodes.(n)) results) }

let begin_ () =
  let levels = Dynarray.create () in
  Dynarray.add_last levels { above = -1; rows = Documents; reason = 0; paths = Dynarray.create () };
  { nodes = Dynarray.create (); places = Dynarray.create (); walks = Dynarray.create (); numbers = Hashtbl.create 32; levels; reasons = 0; looks = 0 }

(* Of an expression that is too large nothing stays, and the others are what they would be without it. *)
let one b e =
  let nodes = Dynarray.length b.nodes and levels = Dynarray.length b.levels in
  b.looks <- 0;
  match node b { slots = []; reason = 0; depth = 0 } (Expr.term e) with
  | n -> if is_unknown b n then -1 else n
  | exception Too_large ->
    for n = nodes to Dynarray.length b.nodes - 1 do
      Hashtbl.remove b.numbers (Dynarray.get b.nodes n)
    done;
    Dynarray.truncate b.nodes nodes;
    Dynarray.truncate b.places nodes;
    Dynarray.truncate b.walks nodes;
    Dynarray.truncate b.levels levels;
    -1

let compile ~field exprs = let b = begin_ () in let results = List.map (one b) exprs in finish b ~field results

let plain e =
  match Expr.term e with
  | Computed { form = Along (names, Computed { form = Root; _ }); _ } when List.compare_length_with names longest <= 0 -> Some (Path.of_names names)
  | _ -> None
