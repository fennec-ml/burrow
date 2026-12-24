type test =
  | Field of int * Selector.test
  | All of test list
  | Any of test list
  | Not_all of test list
  | None_of of test list
  | Unsure

type kind = Total | Least | Greatest | First | Last
type fold = { kind : kind; field : int }
type t = { fields : Path.t array; deciding : int; test : test option; by : int array; folds : fold array; elements : Path.t option }

(* Whoever follows a path calls itself for each name, and can have a small stack. *)
let longest = 100
let is_long path = let rec go n (path : Path.t) = n > longest || Option.fold ~none:false ~some:(go (n + 1)) path.rest in go 1 path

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

module Fields = Numbered (struct type t = Path.t let compare = compare end)
module Folds = Numbered (struct type t = fold let compare = compare end)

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
  | Whole _ -> true

let rec of_test ?collation number : Selector.test -> test = function
  | (At { path; condition; _ } | Value { path; condition; _ }) as test ->
    if is_long path || not (is_by collation condition) then Unsure else Field (number path, test)
  | All l -> All (List.map (of_test ?collation number) l)
  | Any l -> Any (List.map (of_test ?collation number) l)
  | Not_all l -> Not_all (List.map (of_test ?collation number) l)
  | None_of l -> None_of (List.map (of_test ?collation number) l)
  | Whole _ -> Unsure

(* What comes behind it are the fields that do not decide. *)
let beginning ?collation test =
  let fields = Fields.none () in
  let number path = Fields.number fields (Path.unnumbered path) in
  let test = Option.map (of_test ?collation number) test in
  (test, fields.next, number, fields)

(* ---- a group ------------------------------------------------------------------------------------------ *)

type output = Documents of int | Sum of int | Average of int | Value of int

let of_grouping ?collation ?test (g : Grouping.t) =
  let paths : Grouping.fold -> Path.t list = function Count _ -> [] | Sum p | Average p -> [ p ] | Min p | Max p | First p | Last p -> Option.to_list p in
  if List.exists is_long (g.by @ List.concat_map paths g.folds) then None
  else
    let test, deciding, number, fields = beginning ?collation test in
    let by = Array.of_list (List.map number g.by) in
    let folds = Folds.none () in
    let fold = Folds.number folds in
    let value kind path = Value (fold { kind; field = Option.fold ~none:(-1) ~some:number path }) in
    let output : Grouping.fold -> output = function
      | Count k -> Documents k
      | Sum path -> Sum (fold { kind = Total; field = number path })
      | Average path -> Average (fold { kind = Total; field = number path })
      | Min path -> value Least path
      | Max path -> value Greatest path
      | First path -> value First path
      | Last path -> value Last path
    in
    let outputs = List.map output g.folds in
    Some ({ fields = Fields.all fields; deciding; test; by; folds = Folds.all folds; elements = None }, outputs)

let times documents k : Bson.t =
  let n = Int64.of_int documents and by = Int64.of_int k in
  let all = Int64.mul n by in
  if k = 0 || Int64.equal (Int64.div all by) n then Num.of_int64 all else Float (Int64.to_float n *. Int64.to_float by)

let result ~documents ~total ~value = function
  | Documents k -> times documents k
  | Sum n -> Total.sum (total n)
  | Average n -> Total.average (total n)
  | Value n -> value n

(* ---- the values of a field ------------------------------------------------------------------------------ *)

let value t n =
  match t.elements with
  | Some path when Array.mem n t.by ->
    fun doc ->
      let all = ref [] in
      Path.keys path doc (function Some v when v != Path.empty -> all := v :: !all | _ -> ());
      Bson.Array (List.rev !all)
  | _ -> Expr.run (Expr.compile (String ("$" ^ Path.to_string t.fields.(n))))

let of_values ?collation ?test path =
  if is_long path then None
  else
    let test, deciding, number, fields = beginning ?collation test in
    let by = [| number path |] in
    Some { fields = Fields.all fields; deciding; test; by; folds = [||]; elements = Some path }
