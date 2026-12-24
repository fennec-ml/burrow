type test =
  | Field of int * Selector.test
  | All of test list
  | Any of test list
  | Not_all of test list
  | None_of of test list
  | Unsure

type kind = Total | Least | Greatest | First | Last
type fold = { kind : kind; field : int }

type output = Documents of int | Sum of int | Average of int | Value of int | Key of int | Keys of (string * int) list | Constant of string

type result =
  | Groups of { by : int array; folds : fold array; elements : Path.t option; outputs : (string * output) array }
  | Rows of { order : Sorter.t; places : int array; skip : int; most : int }
  | Number

type column = { reads : string list option; value : Bson.t -> Bson.t }
type t = { fields : Path.t array; deciding : int; test : test option; computed : (Formula.t * (int -> column)) option; result : result }

(* Whoever follows a path calls itself for each name, and can have a small stack. *)
let is_long path = let rec go n (path : Path.t) = n > Formula.longest || Option.fold ~none:false ~some:(go (n + 1)) path.rest in go 1 path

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
module Folds = Numbered (struct type t = fold let compare a b = match Int.compare a.field b.field with 0 -> compare a.kind b.kind | c -> c end)
module Results = Numbered (Int)

(* ---- the test --------------------------------------------------------------------------------------- *)

(* Of texts it says what one collation says. *)
let rec is_by collation : Selector.condition -> bool = function
  | Collated { by; _ } -> Option.fold ~none:false ~some:(( == ) by) collation
  | Not l | Element { inner = Itself l; _ } -> List.for_all (is_by collation) l
  | Element { inner = Within test; _ } -> is_all_by collation test
  | _ -> true

and is_all_by collation : Selector.test -> bool = function
  | At { condition; _ } | Value { condition; _ } -> is_by collation condition
  | All l | Any l | Not_all l | None_of l -> List.for_all (is_all_by collation) l
  | Whole _ | Asks _ -> true

let rec of_test ?collation number : Selector.test -> test = function
  | (At { path; condition; _ } | Value { path; condition; _ }) as test ->
    if is_long path || not (is_by collation condition) then Unsure else Field (number path, test)
  | All l -> All (List.map (of_test ?collation number) l)
  | Any l -> Any (List.map (of_test ?collation number) l)
  | Not_all l -> Not_all (List.map (of_test ?collation number) l)
  | None_of l -> None_of (List.map (of_test ?collation number) l)
  | Whole _ | Asks _ -> Unsure

(* What comes behind it are the fields that do not decide. *)
let beginning ?collation test =
  let fields = Fields.none () in
  let number path = Fields.number fields (Path.unnumbered path) in
  let test = Option.map (of_test ?collation number) test in
  (test, fields.next, number, fields)

(* ---- what is computed --------------------------------------------------------------------------------- *)

(* What a group needs of a document: a field, or all of it, or the expression with this number. *)
type part = Field_ of int | Computed of int

type wanted = { expr : Expr.t; is_told : bool  (* its value, for each document that counts *); is_whole : bool  (* it may be the document itself *) }

(* What the stages in front make of a document, and how many of those that ask something let it through. All that is asked of it is asked at once,
   so the last one is kept. *)
let going_through front =
  let last = ref (Bson.Null, (0, Bson.Null)) in
  let rec go passed doc : Pipeline.t -> int * Bson.t = function
    | { kind = Match { asks; _ }; _ } :: _ when not (Matcher.matches asks doc) -> (passed, doc)
    | { kind = Match _; _ } :: rest -> go (passed + 1) doc rest
    | { kind = Change (Some how); _ } :: rest -> go passed (Stage.apply how doc) rest
    | _ -> (max_int, doc)
  in
  fun doc ->
    if fst !last != doc then last := (doc, go 0 doc front);
    snd !last

(* The results of the formula begin with the gates, and those of the expressions that come to the same are one. Of what nobody knows but [Expr.run]
   that is not said. With where each expression has its value, and what each result is. *)
let formula_of number front wanted =
  let is_told k = wanted.(k).is_told in
  let of_all (made : Formula.t) =
    let results = Results.none () and node k = made.results.(made.gates + k) in
    let place k =
      match node k with
      | -1 -> Computed (Results.number results (-1 - k))
      | n -> ( match made.nodes.(n) with Field (0, field) when field >= 0 || wanted.(k).is_whole -> Field_ field | _ -> Computed (Results.number results n))
    in
    let places = Array.init (Array.length wanted) place in
    let nodes = Results.all results in
    let expr n = wanted.(if n < 0 then -1 - n else Option.get (List.find_opt (fun k -> node k = n) (List.init (Array.length wanted) Fun.id))).expr in
    let through = going_through front in
    let column n =
      if n < made.gates then { reads = Pipeline.paths ~asked:[] front; value = (fun doc -> Bool (fst (through doc) > n)) }
      else
        let e = expr nodes.(n - made.gates) in
        let value doc = let passed, made = through doc in if passed = max_int then Expr.run e made else Fold.missing in
        { reads = Pipeline.paths ?asked:(Expr.reads e) front; value }
    in
    let results = Array.append (Array.sub made.results 0 made.gates) (Array.map (Int.max (-1)) nodes) in
    let places = Array.map (function Computed n -> Computed (made.gates + n) | field -> field) places in
    (places, if results = [||] then None else Some ({ made with results }, column))
  in
  Option.map of_all (Formula.compile ~field:number ~front ~is_told (List.map (fun wanted -> wanted.expr) (Array.to_list wanted)))

(* ---- a group ------------------------------------------------------------------------------------------ *)

let of_grouping ?collation ?test ?(front = []) (g : Grouping.t) =
  let test, deciding, number, fields = beginning ?collation test in
  let wanted = Dynarray.create () in
  let part ?(is_told = true) ?(is_whole = false) expr =
    match if List.is_empty front then Expr.names expr else None with
    | Some [] when is_whole -> Field_ (-1)
    | Some (_ :: _ as names) when List.compare_length_with names Formula.longest <= 0 -> Field_ (number (Path.of_names names))
    | _ -> Dynarray.add_last wanted { expr; is_told; is_whole }; Computed (Dynarray.length wanted - 1)
  in
  let value = part ~is_whole:true in
  let by = List.map part g.by in
  let asked (what : Grouping.fold) =
    match (Grouping.count what, what) with
    | Some k, _ -> Either.Left k
    | None, (Sum e | Average e) -> Right (Total, part e)
    | None, Min e -> Right (Least, value e)
    | None, Max e -> Right (Greatest, value e)
    | None, First e -> Right (First, value ~is_told:false e)
    | None, (Last e) -> Right (Last, value e)
    | None, Other -> assert false
  in
  let folds = List.map asked g.folds in
  let make (places, computed) =
    let place = function Field_ n -> n | Computed k -> ( match places.(k) with Field_ n -> n | Computed n -> fields.next + n) in
    let all = Folds.none () in
    let output (what : Grouping.fold) = function
      | Either.Left k -> Documents k
      | Right (kind, part) -> (
        let n = Folds.number all { kind; field = place part } in
        match what with Sum _ -> Sum n | Average _ -> Average n | _ -> Value n)
    in
    let id =
      match g.id with
      | Constant v -> Constant (Codec.encode (Document [ ("", v) ]))
      | Itself -> Key 0
      | Fields names -> Keys (List.mapi (fun n name -> (name, n)) names)
    in
    let outputs = Array.of_list (("_id", id) :: List.combine g.names (List.map2 output g.folds folds)) in
    let result = Groups { by = Array.of_list (List.map place by); folds = Folds.all all; elements = None; outputs } in
    { fields = Fields.all fields; deciding; test; computed; result }
  in
  Option.map make (if Dynarray.length wanted = 0 && List.is_empty front then Some ([||], None) else formula_of number front (Dynarray.to_array wanted))

let of_order ?collation ?test order ~skip ~most =
  let paths = Sorter.paths order in
  if List.exists is_long paths then None
  else
    let test, deciding, number, fields = beginning ?collation test in
    let places = Array.of_list (List.map number paths) in
    Some { fields = Fields.all fields; deciding; test; computed = None; result = Rows { order; places; skip; most } }

let of_test ?collation test =
  let test, deciding, _, fields = beginning ?collation (Some test) in
  { fields = Fields.all fields; deciding; test; computed = None; result = Number }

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
  if is_long path then None
  else
    let test, deciding, number, fields = beginning ?collation test in
    let by = [| number path |] in
    let result = Groups { by; folds = [||]; elements = Some path; outputs = [| ("_id", Key 0) |] } in
    Some { fields = Fields.all fields; deciding; test; computed = None; result }
