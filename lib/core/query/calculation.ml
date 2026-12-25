type test =
  | Field of int * Selector.test
  | All of test list
  | Any of test list
  | Not_all of test list
  | None_of of test list
  | Unsure

type kind =
  | Total
  | Least
  | Greatest
  | First
  | Last
  | Each
  | Each_once
  | Moments
  | First_ones
  | Last_ones
  | Least_ones
  | Greatest_ones
  | Numbers

type rank = { most : int; order : (int * bool) array }
type fold = { kind : kind; field : int; rank : rank option }

type output =
  | Documents of int
  | Sum of int
  | Average of int
  | Value of int
  | Elements of int
  | Deviation_of_all of int
  | Deviation_of_some of int
  | Key of int
  | Keys of (string * int) list
  | Constant of string
  | Ranked of int * bool
  | Shares of int * bool * float list

type result =
  | Groups of { by : int array; folds : fold array; elements : Path.t option; outputs : (string * output) array }
  | Rows of { order : Sorter.t; places : int array; skip : int; most : int; turned : bool }
  | Number

type column = { reads : string list option; value : Bson.t -> Bson.t }
type t = { fields : Path.t array; deciding : int; test : test option; own : int; computed : (Formula.t * (int -> column)) option; result : result }

(* Each has the number in the order in which they came first. *)
module Numbered (Of : Map.OrderedType) = struct
  module Numbers = Map.Make (Of)

  type t = { mutable numbers : int Numbers.t; mutable all : Of.t list; mutable next : int }

  let none () = { numbers = Numbers.empty; all = []; next = 0 }
  let all t = Array.of_list (List.rev t.all)

  let number t x =
    match Numbers.find_opt x t.numbers with
    | Some n -> n
    | None ->
      let n = t.next in
      t.numbers <- Numbers.add x n t.numbers;
      t.all <- x :: t.all;
      t.next <- n + 1;
      n
end

module Fields = Numbered (Path)
module Folds = Numbered (struct
  type t = fold

  let compare a b =
    match Int.compare a.field b.field with
    | 0 -> ( match compare a.kind b.kind with 0 -> if a.rank == b.rank then 0 else compare a.rank b.rank | c -> c)
    | c -> c
end)
module Results = Numbered (struct
  type t = int * string

  let compare (a, x) (b, y) = match Int.compare a b with 0 -> String.compare x y | c -> c
end)

(* Each name that leads to others takes room for the documents of a whole batch. *)
let most_deep = 1000

let are_too_deep (fields : Fields.t) =
  let rec deep n ({ rest; _ } : Path.t) = match rest with None -> n | Some rest -> deep (n + 1) rest in
  List.fold_left deep 0 fields.all > most_deep

let unless_too_deep fields make = function Some made when not (are_too_deep fields) -> Some (make made) | _ -> None

(* ---- the test --------------------------------------------------------------------------------------- *)

let rec of_test ?collation number : Selector.test -> test = function
  | (At { path; condition; _ } | Value { path; condition; _ }) as test ->
    if Formula.is_long path || not (Formula.is_by collation condition) then Unsure else Field (number path, test)
  | All l -> All (List.map (of_test ?collation number) l)
  | Any l -> Any (List.map (of_test ?collation number) l)
  | Not_all l -> Not_all (List.map (of_test ?collation number) l)
  | None_of l -> None_of (List.map (of_test ?collation number) l)
  | Whole _ | Asks _ | Runs _ -> Unsure

(* What comes behind it are the fields that do not decide. *)
let beginning ?collation test =
  let fields = Fields.none () in
  let number path = Fields.number fields (Path.unnumbered path) in
  let test = Option.map (of_test ?collation number) test in
  (test, fields.next, number, fields)

(* What a test computes is asked where all else is computed, of the documents that pass the rest of it: [make] gets both. If that cannot be done there it gets
   the test as it is. *)
let in_two make test =
  let rec parts : Selector.test -> Selector.test list = function All l -> List.concat_map parts l | test -> [ test ] in
  match test with
  | Some whole when Selector.computes whole -> (
    let own, others = List.partition Selector.computes (parts whole) in
    match make ~own:(Some (Selector.All own)) (if others = [] then None else Some (Selector.All others)) with None -> make ~own:None test | made -> made)
  | _ -> make ~own:None test

(* ---- what is computed --------------------------------------------------------------------------------- *)

(* What a group needs of a document: a field, or all of it, or the expression with this number. *)
type part = Field_ of int | Computed of int

type asked = {
  expr : Expr.t;
  is_told : bool;  (* its value, for each document that counts *)
  is_whole : bool;  (* it may be the document itself *)
  as_ : string;  (* what the value is taken as: expressions that C sees alike can differ where it asks OCaml *)
}


let all_of reads =
  let add all reads = match (all, reads) with Some all, Some reads -> Some (List.rev_append reads all) | _ -> None in
  List.fold_left add (Some []) reads

let rec read_by : Selector.test -> string list option = function
  | At { path; _ } | Value { path; _ } -> Some [ Path.to_string path ]
  | Asks e -> Expr.reads e
  | All l | Any l | Not_all l | None_of l -> all_of (List.map read_by l)
  | Whole _ | Runs _ -> None

(* What the stages in front make of a document, and how many of those that ask something let it through, first of all the test. All that is asked of it is
   asked at once, so the last one is kept. *)
let going_through own front =
  let last = ref (Bson.Null, (0, Bson.Null)) in
  let rec go passed doc : Pipeline.t -> int * Bson.t = function
    | { kind = Match { asks; _ }; _ } :: _ when not (Matcher.matches asks doc) -> (passed, doc)
    | { kind = Match _; _ } :: rest -> go (passed + 1) doc rest
    | { kind = Change (Some how); _ } :: rest -> go passed (Stage.apply how doc) rest
    | _ -> (max_int, doc)
  in
  let begun doc = match own with None -> go 0 doc front | Some test -> if Matcher.passes test doc then go 1 doc front else (0, doc) in
  fun doc ->
    if fst !last != doc then last := (doc, begun doc);
    snd !last

let gates_before front =
  let before n (stage : Pipeline.stage) = ((match stage.kind with Match _ -> n + 1 | _ -> n), n) in
  let all, each = List.fold_left_map before 0 front in
  each @ [ all ]

(* The results of the formula begin with the gates, and those of the expressions that come to the same are one. Of what nobody knows but [Expr.run]
   that is not said. With where each expression has its value, and what each result is. *)
let formula_of ?collation number ~own ?(front = []) wanted =
  let is_told k = wanted.(k).is_told in
  let of_all (made : Formula.t) =
    let results = Results.none () and node k = made.results.(made.gates + k) in
    let place k =
      match node k with
      | -1 -> Computed (Results.number results (-1 - k, ""))
      | n -> ( match made.nodes.(n) with Field (0, field) when field >= 0 || wanted.(k).is_whole -> Field_ field | _ -> Computed (Results.number results (n, wanted.(k).as_)))
    in
    let places = Array.init (Array.length wanted) place in
    let nodes = Results.all results in
    let is_that n as_ k = node k = n && String.equal wanted.(k).as_ as_ in
    let expr (n, as_) = wanted.(if n < 0 then -1 - n else Option.get (List.find_opt (is_that n as_) (List.init (Array.length wanted) Fun.id))).expr in
    let through = going_through own front and reads asked = all_of [ Option.fold ~none:(Some []) ~some:read_by own; Pipeline.paths ?asked front ] in
    let column n =
      if n < made.gates then { reads = reads (Some []); value = (fun doc -> Bool (fst (through doc) > n)) }
      else
        let e = expr nodes.(n - made.gates) in
        let value doc = let passed, made = through doc in if passed = max_int then Expr.run e made else Fold.missing in
        { reads = reads (Expr.reads e); value }
    in
    let results = Array.append (Array.sub made.results 0 made.gates) (Array.map (fun (n, _) -> Int.max (-1) n) nodes) in
    let places = Array.map (function Computed n -> Computed (made.gates + n) | field -> field) places in
    (places, if results = [||] then None else Some ({ made with results }, column))
  in
  if Option.is_none own && List.is_empty front && wanted = [||] then Some ([||], None)
  else Option.map of_all (Formula.compile ~field:number ?collation ?test:own ~front ~is_told (List.map (fun wanted -> wanted.expr) (Array.to_list wanted)))

(* Two orders can go by the same field, and by another element of an array there. *)
let place_in order n =
  let part (e, dir) = Printf.sprintf "%s %d" (Option.fold ~none:"" ~some:(String.concat " ") (Expr.reads e)) dir in
  String.concat "," (string_of_int n :: List.map part order)

let gates_of own = if Option.is_none own then 0 else 1

(* ---- a group ------------------------------------------------------------------------------------------ *)

let of_grouping ?collation ?test ?(front = []) (g : Grouping.t) =
  test |> in_two @@ fun ~own test ->
  let test, deciding, number, fields = beginning ?collation test in
  let wanted = Dynarray.create () in
  let part ?(is_told = true) ?(is_whole = false) ?(as_ = "") expr =
    match if List.is_empty front then Expr.names expr else None with
    | Some [] when is_whole -> Field_ (-1)
    | Some (_ :: _ as names) when List.compare_length_with names Formula.longest <= 0 -> Field_ (number (Path.of_names names))
    | _ -> Dynarray.add_last wanted { expr; is_told; is_whole; as_ }; Computed (Dynarray.length wanted - 1)
  in
  let value = part ~is_whole:true in
  let by = List.map part g.by in
  let asked (what : Grouping.fold) =
    match (Grouping.count what, what) with
    | Some k, _ -> Either.Left k
    | None, (Sum e | Average e) -> Right (Total, part e, None)
    | None, Min e -> Right (Least, value e, None)
    | None, Max e -> Right (Greatest, value e, None)
    | None, First e -> Right (First, value ~is_told:false e, None)
    | None, Last e -> Right (Last, value e, None)
    | None, Push e -> Right (Each, value e, None)
    | None, Add_to_set e -> Right (Each_once, value e, None)
    | None, (Deviation_of_all e | Deviation_of_some e) -> Right (Moments, part e, None)
    | None, Shares { input; _ } -> Right (Numbers, part input, None)
    | None, Ranked { ranking; most; order; value = e; _ } ->
      let kind = match ranking with First_ones -> First_ones | Last_ones -> Last_ones | Least_ones -> Least_ones | Greatest_ones -> Greatest_ones in
      Right (kind, value e, Some (most, List.mapi (fun n (e, dir) -> (value ~as_:(if kind = Least_ones || kind = Greatest_ones then "" else place_in order n) e, dir < 0)) order))
    | None, Other -> assert false
  in
  let folds = List.map asked g.folds in
  let make (places, computed) =
    let place = function Field_ n -> n | Computed k -> ( match places.(k) with Field_ n -> n | Computed n -> fields.next + n) in
    let all = Folds.none () in
    let output (what : Grouping.fold) = function
      | Either.Left k -> Documents k
      | Right (kind, part, rank) -> (
        let rank = Option.map (fun (most, order) -> { most; order = Array.of_list (List.map (fun (part, down) -> (place part, down)) order) }) rank in
        let n = Folds.number all { kind; field = place part; rank } in
        match what with
        | Sum _ -> Sum n
        | Average _ -> Average n
        | Push _ | Add_to_set _ -> Elements n
        | Deviation_of_all _ -> Deviation_of_all n
        | Deviation_of_some _ -> Deviation_of_some n
        | Ranked { single; _ } -> Ranked (n, single)
        | Shares { single; shares; _ } -> Shares (n, single, shares)
        | _ -> Value n)
    in
    let id =
      match g.id with
      | Constant v -> [ ("_id", Constant (Codec.encode (Document [ ("", v) ]))) ]
      | Itself -> [ ("_id", Key 0) ]
      | Fields names -> [ ("_id", Keys (List.mapi (fun n name -> (name, n)) names)) ]
      | Left_out -> []
    in
    let outputs = Array.of_list (id @ List.combine g.names (List.map2 output g.folds folds)) in
    let result = Groups { by = Array.of_list (List.map place by); folds = Folds.all all; elements = None; outputs } in
    { fields = Fields.all fields; deciding; test; own = gates_of own; computed; result }
  in
  unless_too_deep fields make (formula_of ?collation number ~own ~front (Dynarray.to_array wanted))

(* for who asks for nothing that has to be computed, but in the test *)
let of_fields ?collation test result =
  test |> in_two @@ fun ~own test ->
  let test, deciding, number, fields = beginning ?collation test in
  let result = result number in
  let made (_, computed) = { fields = Fields.all fields; deciding; test; own = gates_of own; computed; result } in
  unless_too_deep fields made (formula_of ?collation number ~own [||])

let of_order ?collation ?test ?(by_id = false) order ~skip ~most =
  let order, turned = match if by_id then Sorter.before "_id" order else None with Some (order, dir) -> (order, dir < 0) | None -> (order, false) in
  let paths = Sorter.paths order in
  if List.exists Formula.is_long paths then None
  else of_fields ?collation test (fun number -> Rows { order; places = Array.of_list (List.map number paths); skip; most; turned })

let of_test ?collation test =
  let unsure = { fields = [||]; deciding = 0; test = Some Unsure; own = 0; computed = None; result = Number } in
  Option.value (of_fields ?collation (Some test) (Fun.const Number)) ~default:unsure

(* ---- what it reads ---------------------------------------------------------------------------------------- *)

let rec is_sure = function
  | Field (_, test) -> Formula.each_condition ~others:false Formula.is_asked_there test
  | All l | Any l | Not_all l | None_of l -> List.for_all is_sure l
  | Unsure -> false

let reads_only_fields t =
  Option.fold ~none:true ~some:is_sure t.test
  && Option.fold ~none:true ~some:(fun (formula, _) -> Formula.reads_only_fields formula) t.computed
  && match t.result with Groups { folds; _ } -> Array.for_all (fun fold -> fold.field >= 0) folds | Rows _ | Number -> true

(* ---- the values of a field ------------------------------------------------------------------------------ *)

let column t n =
  match (t.computed, t.result) with
  | Some (_, column), _ when n >= Array.length t.fields -> column (n - Array.length t.fields)
  | _, Groups { elements = Some path; by; _ } when Array.mem n by ->
    let value doc =
      let all = ref [] in
      Path.keys path doc (function Some v when v != Path.empty -> all := v :: !all | _ -> ());
      Bson.Array (List.rev !all)
    in
    { reads = Some [ Path.to_string path ]; value }
  | _ -> let e = Expr.compile (String ("$" ^ Path.to_string t.fields.(n))) in { reads = Expr.reads e; value = Expr.run e }

let of_values ?collation ?test path =
  if Formula.is_long path then None
  else of_fields ?collation test (fun number -> Groups { by = [| number path |]; folds = [||]; elements = Some path; outputs = [| ("_id", Key 0) |] })

(* ---- whatever is done with those that a query finds ------------------------------------------------------- *)

type wanted = How_many | Values of Path.t | Grouped of Pipeline.t * Grouping.t | First of { order : Sorter.t; by_id : bool; skip : int; most : int }

let wanted pipeline =
  match Aggregate.counting pipeline with
  | Some _ -> Some How_many
  | None -> Option.map (fun (front, grouping, _) -> Grouped (front, grouping)) (Aggregate.grouping pipeline)

let of_ wanted ?collation ?test () =
  match wanted with
  | How_many -> Option.map (of_test ?collation) test
  | Values path -> of_values ?collation ?test path
  | Grouped (front, grouping) -> of_grouping ?collation ?test ~front grouping
  | First { order; by_id; skip; most } -> of_order ?collation ?test ~by_id order ~skip ~most
