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

type column = { reads : string list option; value : int list -> Bson.t -> Bson.t }
type computed = (Formula.t * (int -> column)) option
type place = Element | Its_number | Above of int | Inside of int

type unwound = {
  array : int;
  names : int;
  keeps : bool;
  inside : Path.t array;
  fields : Path.t array;
  places : place array;
  computed : computed;
  seen : string list option -> (Bson.t -> Bson.t) -> column;
}

type t = { fields : Path.t array; deciding : int; test : test option; own : int; computed : computed; result : result; unwound : unwound list }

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

(* C has rows of each level at the same time *)
let most_unwound = 16

let are_too_deep (fields : Fields.t) =
  let rec deep n ({ rest; _ } : Path.t) = match rest with None -> n | Some rest -> deep (n + 1) rest in
  List.fold_left deep 0 fields.all > most_deep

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
  let test = Option.map (of_test ?collation (fun path -> Fields.number fields (Path.unnumbered path))) test in
  (test, fields)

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
  only : Path.t option;  (* only this field of the documents will do, or else a value that is all there *)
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

(* Of each stage the level of its documents, and how many gates of that they come through. *)
let gates_before front =
  let before (level, gates) (stage : Pipeline.stage) =
    ((match stage.kind with Match _ -> (level, gates + 1) | Unwind _ -> (level + 1, 0) | _ -> (level, gates)), (level, gates))
  in
  let all, each = List.fold_left_map before (0, 0) front in
  each @ [ all ]

(* The stages in front, as far as the next [$unwind]: what comes behind that has other documents, each of an element. *)
type stretch = {
  entered : Stage.unwinding option;
  stages : Pipeline.t;
  reads : string list option -> string list option;  (* what has to be read of a document for what is asked of the last one *)
  into : int list -> Bson.t -> Bson.t;  (* the one that comes to them, of the elements with these numbers: the last one first *)
  seen : string list option -> (Bson.t -> Bson.t) -> column;  (* what that one has *)
}

let stretches own front =
  let first = lazy (Option.fold ~none:(Some []) ~some:read_by own) in
  let rec go own before entered into front =
    let rec split before : Pipeline.t -> _ = function
      | ({ kind = Unwind by; _ } as stage) :: rest -> (List.rev before, Some (by, stage, rest))
      | stage :: rest -> split (stage :: before) rest
      | [] -> (front, None)
    in
    let stages, next = split [] front in
    let reading before asked = all_of [ Lazy.force first; Pipeline.paths ?asked before ] in
    let seen reads value = { reads = reading before reads; value = (fun places doc -> value (into places doc)) } in
    let before = if List.is_empty before then stages else before @ stages in
    let one = { entered; stages; reads = reading before; into; seen } in
    match next with
    | Some (by, stage, rest) ->
      let through = going_through own stages and last = ref (Bson.Null, [||]) in
      let into places doc =
        let made = snd (through (into (List.tl places) doc)) in
        if fst !last != made then last := (made, Array.of_list (Flow.run (stage.flow Pipeline.nobody) (Seq.return made)));
        (snd !last).(List.hd places)
      in
      one :: go None (before @ [ stage ]) (Some by) into rest
    | None -> [ one ]
  in
  go own [] None (fun _ doc -> doc) front

(* The results of the formula begin with the gates, and those of the expressions that come to the same are one. Of what nobody knows but [Expr.run]
   that is not said. With where each expression has its value, and what each result is. *)
let formula_of ?collation (fields : Fields.t) ~own (stretch : stretch) wanted =
  let is_told k = wanted.(k).is_told in
  let field path = Fields.number fields (Path.unnumbered path) in
  let of_all (made : Formula.t) =
    let results = Results.none () and node k = made.results.(made.gates + k) in
    let is_there field k =
      let is_it path = Fields.Numbers.find_opt path fields.numbers = Some field in
      if field < 0 then wanted.(k).is_whole else Option.fold ~none:true ~some:is_it wanted.(k).only
    in
    let place k =
      match node k with
      | -1 -> Computed (Results.number results (-1 - k, ""))
      | n -> ( match made.nodes.(n) with Field (0, field) when is_there field k -> Field_ field | _ -> Computed (Results.number results (n, wanted.(k).as_)))
    in
    let places = Array.init (Array.length wanted) place in
    let nodes = Results.all results in
    let is_that n as_ k = node k = n && String.equal wanted.(k).as_ as_ in
    let expr (n, as_) = wanted.(if n < 0 then -1 - n else Option.get (List.find_opt (is_that n as_) (List.init (Array.length wanted) Fun.id))).expr in
    let through = going_through own stretch.stages in
    let through places doc = through (stretch.into places doc) in
    let column n =
      if n < made.gates then { reads = stretch.reads (Some []); value = (fun places doc -> Bool (fst (through places doc) > n)) }
      else
        let e = expr nodes.(n - made.gates) in
        let value places doc = let passed, made = through places doc in if passed = max_int then Expr.run e made else Fold.missing in
        { reads = stretch.reads (Expr.reads e); value }
    in
    let results = Array.append (Array.sub made.results 0 made.gates) (Array.map (fun (n, _) -> Int.max (-1) n) nodes) in
    let places = Array.map (function Computed n -> Computed (made.gates + n) | field -> field) places in
    (places, if Array.length results = 0 then None else Some ({ made with results }, column))
  in
  if Option.is_none own && List.is_empty stretch.stages && Array.length wanted = 0 then Some ([||], None)
  else
    Option.map of_all (Formula.compile ~field ?collation ?test:own ~front:stretch.stages ~is_told (List.map (fun wanted -> wanted.expr) (Array.to_list wanted)))

(* Two orders can go by the same field, and by another element of an array there. *)
let place_in order n =
  let part (e, dir) = Printf.sprintf "%s %d" (Option.fold ~none:"" ~some:(String.concat " ") (Expr.reads e)) dir in
  String.concat "," (string_of_int n :: List.map part order)

let gates_of own = if Option.is_none own then 0 else 1

(* ---- one level behind the other ------------------------------------------------------------------------ *)

(* What is asked of the documents that come to one stretch: some fields, and what is computed. *)
type level = { stretch : stretch; asked_fields : Fields.t; wanted : asked Dynarray.t }

let level stretch asked_fields = { stretch; asked_fields; wanted = Dynarray.create () }

let part level ?(is_told = true) ?(is_whole = false) ?(as_ = "") ?only expr =
  match if List.is_empty level.stretch.stages then Expr.names expr else None with
  | Some [] when is_whole -> Field_ (-1)
  | Some (_ :: _ as names) when List.compare_length_with names Formula.longest <= 0 -> Field_ (Fields.number level.asked_fields (Path.of_names names))
  | _ -> Dynarray.add_last level.wanted { expr; is_told; is_whole; as_; only }; Computed (Dynarray.length level.wanted - 1)

let expr_of path = Expr.compile (String ("$" ^ Path.to_string path))
let rec names_of (path : Path.t) = path.name :: Option.fold ~none:[] ~some:names_of path.rest
let rec below path other = match (path, other) with [], rest -> Some rest | a :: path, b :: other when String.equal a b -> below path other | _ -> None

exception Not_there

(* Where the documents of an element have a field: in the element, or where the one that it was taken out of has it. *)
let place_of { Stage.at; index; _ } inside above path =
  let names = names_of path and at = Path.names at in
  match (below at names, index) with
  | _, Some index when Path.meets index (Path.to_string path) -> if names = [ index ] then Its_number else raise_notrace Not_there
  | Some [], _ -> Element
  | Some rest, _ -> Inside (Fields.number inside (Path.of_names rest))
  | None, _ -> if below names at = None then Above (above path) else raise_notrace Not_there

(* All levels, from the last one to the first: where each part of the last one is, what is computed of the documents, and what of the elements. A field that a stage
   has made goes on as what it is, and a condition would ask more of one that is inside of it. *)
let rec close ?collation ~own (level : level) above =
  let is_first = List.is_empty above in
  let own_ = if is_first then own else None and wanted = Dynarray.to_array level.wanted in
  let is_whole made = (not is_first) && Array.exists (( = ) (Formula.Field (0, -1))) made in
  match formula_of ?collation level.asked_fields ~own:own_ level.stretch wanted with
  | Some (_, Some ({ nodes; _ }, _)) when is_whole nodes -> None
  | Some (places, _) when Array.exists2 (fun place { only; _ } -> match (place, only) with Computed _, Some { rest = Some _; _ } -> true | _ -> false) places wanted -> None
  | None -> None
  | Some _ when are_too_deep level.asked_fields -> None
  | Some (places, computed) -> (
    let fields = level.asked_fields in
    let number = function Field_ n -> n | Computed k -> ( match places.(k) with Field_ n -> n | Computed n -> fields.next + n) in
    match (level.stretch.entered, above) with
    | Some by, before :: above when not (Path.has_number (Path.parse by.at) || Option.fold ~none:false ~some:(fun index -> String.contains index '.' || Path.meets index by.at) by.index) -> (
      let inside = Fields.none () and at = Path.of_names (Path.names by.at) and parts = Dynarray.create () in
      let asked path = Dynarray.add_last parts (part before ~only:path (expr_of path)); Dynarray.length parts - 1 in
      match (asked at, Array.map (place_of by inside asked) (Fields.all fields)) with
      | exception Not_there -> None
      | array, places ->
        let behind (number_above, first, unwound) =
          let number_above n = number_above (Dynarray.get parts n) in
          let place = function Above n -> Above (number_above n) | (Element | Its_number | Inside _) as place -> place in
          let names = List.length (names_of at) in
          let one = { array = number_above array; names; keeps = by.keeps; inside = Fields.all inside; fields = Fields.all fields; places = Array.map place places; computed; seen = level.stretch.seen } in
          (number, first, unwound @ [ one ])
        in
        if are_too_deep inside then None else Option.map behind (close ?collation ~own before above))
    | Some _, _ -> None
    | None, _ -> Some (number, computed, []))

(* ---- a group ------------------------------------------------------------------------------------------ *)

let of_grouping ?collation ?test ?(front = []) (g : Grouping.t) =
  test |> in_two @@ fun ~own test ->
  let test, first = beginning ?collation test in
  let deciding = first.next in
  let above, last =
    let next (above, before) stretch = (before :: above, level stretch (Fields.none ())) in
    match stretches own front with [] -> assert false | stretch :: rest -> List.fold_left next ([], level stretch first) rest
  in
  let value = part last ~is_whole:true in
  let by = List.map (part last) g.by in
  let asked (what : Grouping.fold) =
    match (Grouping.count what, what) with
    | Some k, _ -> Either.Left k
    | None, (Sum e | Average e) -> Right (Total, part last e, None)
    | None, Min e -> Right (Least, value e, None)
    | None, Max e -> Right (Greatest, value e, None)
    | None, First e -> Right (First, value ~is_told:false e, None)
    | None, Last e -> Right (Last, value e, None)
    | None, Push e -> Right (Each, value e, None)
    | None, Add_to_set e -> Right (Each_once, value e, None)
    | None, (Deviation_of_all e | Deviation_of_some e) -> Right (Moments, part last e, None)
    | None, Shares { input; _ } -> Right (Numbers, part last input, None)
    | None, Ranked { ranking; most; order; value = e; _ } ->
      let kind = match ranking with First_ones -> First_ones | Last_ones -> Last_ones | Least_ones -> Least_ones | Greatest_ones -> Greatest_ones in
      Right (kind, value e, Some (most, List.mapi (fun n (e, dir) -> (value ~as_:(if kind = Least_ones || kind = Greatest_ones then "" else place_in order n) e, dir < 0)) order))
    | None, Other -> assert false
  in
  let folds = List.map asked g.folds in
  let make (place, computed, unwound) =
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
    let folds = Folds.all all in
    let result = Groups { by = Array.of_list (List.map place by); folds; elements = None; outputs } in
    (* nobody has the document of an element, and only the first one of a group may be asked for what can fail *)
    let has_no_document { kind; field; rank } =
      field < 0 || (kind = First && field >= last.asked_fields.next) || Option.fold ~none:false ~some:(fun rank -> Array.exists (fun (field, _) -> field < 0) rank.order) rank
    in
    if (not (List.is_empty unwound)) && Array.exists has_no_document folds then None
    else Some { fields = Fields.all first; deciding; test; own = gates_of own; computed; result; unwound }
  in
  if List.compare_length_with above most_unwound > 0 then None else Option.bind (close ?collation ~own last above) make

(* for who asks for nothing that has to be computed, but in the test *)
let of_fields ?collation test result =
  test |> in_two @@ fun ~own test ->
  let test, fields = beginning ?collation test in
  let deciding = fields.next in
  let result = result (fun path -> Fields.number fields (Path.unnumbered path)) in
  let made (_, computed, unwound) = { fields = Fields.all fields; deciding; test; own = gates_of own; computed; result; unwound } in
  Option.map made (close ?collation ~own (level (List.hd (stretches own [])) fields) [])

let of_order ?collation ?test ?(by_id = false) order ~skip ~most =
  let order, turned = match if by_id then Sorter.before "_id" order else None with Some (order, dir) -> (order, dir < 0) | None -> (order, false) in
  let paths = Sorter.paths order in
  if List.exists Formula.is_long paths then None
  else of_fields ?collation test (fun number -> Rows { order; places = Array.of_list (List.map number paths); skip; most; turned })

let of_test ?collation test =
  let unsure = { fields = [||]; deciding = 0; test = Some Unsure; own = 0; computed = None; result = Number; unwound = [] } in
  Option.value (of_fields ?collation (Some test) (Fun.const Number)) ~default:unsure

(* Each name that leads to others takes room for a whole batch of documents, and a question can have twenty thousand. *)
let%test_unit "with very many names in names there is no calculation" =
  let paths n = List.init n (fun k -> String.concat "." (List.init 100 (Printf.sprintf "a%d_%d" k))) in
  let is_grouped paths =
    let fold k path = (Printf.sprintf "s%d" k, Bson.doc [ ("$sum", Bson.str ("$" ^ path)) ]) in
    let stage = Bson.doc [ ("$group", Bson.doc (("_id", Bson.Null) :: List.mapi fold paths)) ] in
    let front, by, _ = Option.get (Aggregate.grouping (Aggregate.compile [ stage ])) in
    Option.is_some (of_grouping ~front by)
  in
  let is_tested paths =
    let selector = Bson.doc (List.map (fun path -> (path, Bson.int 1)) paths) in
    Array.length (of_test (Matcher.test (Matcher.compile selector))).fields > 0
  in
  Hunt_unit.check "a thousand" (is_grouped (paths 10) && is_tested (paths 10));
  Hunt_unit.check "and more" (not (is_grouped (paths 11) || is_tested (paths 11)))

(* ---- what it reads ---------------------------------------------------------------------------------------- *)

let rec is_sure = function
  | Field (_, test) -> Formula.each_condition ~others:false Formula.is_asked_there test
  | All l | Any l | Not_all l | None_of l -> List.for_all is_sure l
  | Unsure -> false

let reads_only_fields (t : t) =
  let are_enough = Option.fold ~none:true ~some:(fun (formula, _) -> Formula.reads_only_fields formula) in
  Option.fold ~none:true ~some:is_sure t.test
  && are_enough t.computed
  && List.for_all (fun (unwound : unwound) -> are_enough unwound.computed) t.unwound
  && match t.result with Groups { folds; _ } -> Array.for_all (fun fold -> fold.field >= 0) folds | Rows _ | Number -> true

(* ---- the values of a field ------------------------------------------------------------------------------ *)

let column ?(level = 0) (t : t) n =
  let fields, computed, seen =
    match if level = 0 then None else List.nth_opt t.unwound (level - 1) with
    | Some { fields; computed; seen; _ } -> (fields, computed, seen)
    | None -> (t.fields, t.computed, fun reads value -> { reads; value = Fun.const value })
  in
  match (computed, List.nth_opt t.unwound level, t.result) with
  | Some (_, column), _, _ when n >= Array.length fields -> column (n - Array.length fields)
  (* who takes an array apart does not look for it in others *)
  | _, Some { array; _ }, _ when array = n -> seen (Some [ Path.to_string fields.(n) ]) (fun doc -> Option.value (Path.find fields.(n) doc) ~default:Fold.missing)
  | _, None, Groups { elements = Some path; by; _ } when Array.mem n by ->
    let value _ doc =
      let all = ref [] in
      Path.keys path doc (function Some v when v != Path.empty -> all := v :: !all | _ -> ());
      Bson.Array (List.rev !all)
    in
    { reads = Some [ Path.to_string path ]; value }
  | _ -> let e = expr_of fields.(n) in seen (Expr.reads e) (Expr.run e)

let of_values ?collation ?test path =
  if Formula.is_long path then None
  else of_fields ?collation test (fun number -> Groups { by = [| number path |]; folds = [||]; elements = Some path; outputs = [| ("_id", Key 0) |] })

let%fixture path name = Path.of_names (String.split_on_char '.' name)

let%test_unit "whether the fields are all that has to be known" =
  let of_group ?(test = "{}") stages =
    let front, by, _ = Option.get (Aggregate.grouping (Aggregate.compile (List.map Ejson.of_string stages))) in
    Option.get (of_grouping ~test:(Matcher.test (Matcher.compile (Ejson.of_string test))) ~front by)
  in
  let is expected ?test stages =
    let what = String.concat ", " (Option.to_list test @ stages) in
    Hunt_unit.check_eq what ~show:string_of_bool ~expected ~got:(reads_only_fields (of_group ?test stages))
  in
  let by_key fold = Printf.sprintf {|{"$group": {"_id": "$k", "v": %s}}|} fold in
  let unknown = {|{"$dateToParts": {"date": "$t"}}|} in
  List.iter (fun fold -> is true [ by_key fold ])
    [ {|{"$sum": 1}|}; {|{"$first": "$a"}|}; {|{"$sum": {"$multiply": ["$a", "$b"]}}|}; {|{"$max": {"$dateToString": {"date": "$t"}}}|};
      {|{"$sum": {"$switch": {"branches": [{"case": "$a", "then": 1}]}}}|} ];
  List.iter (fun fold -> is false [ by_key fold ])
    [ {|{"$first": "$$ROOT"}|}; {|{"$sum": {"$bsonSize": "$$ROOT"}}|}; {|{"$sum": {"$sum": {"$map": {"input": "$items", "in": "$$this.n"}}}}|};
      Printf.sprintf {|{"$max": %s}|} unknown; Printf.sprintf {|{"$max": {"$ifNull": ["$a", %s]}}|} unknown ];
  is false [ {|{"$group": {"_id": "$$ROOT"}}|} ];
  let count = by_key {|{"$sum": 1}|} in
  List.iter (fun test -> is true ~test [ count ])
    [ {|{"a": {"$gt": 5}, "b.c": null}|}; {|{"$expr": {"$gt": ["$a", "$b"]}}|}; {|{"$or": [{"a": 5}, {"$expr": {"$lt": [{"$add": ["$a", 1]}, "$b"]}}]}|} ];
  List.iter (fun test -> is false ~test [ count ])
    [ {|{"a": {"$mod": [5, 0]}}|}; {|{"a": 5, "b": {"$not": {"$regex": "a.*b"}}}|}; {|{"$jsonSchema": {"required": ["a"]}}|};
      Printf.sprintf {|{"$expr": {"$eq": ["$a", %s]}}|} unknown; {|{"$expr": {"$gt": [{"$bsonSize": "$$ROOT"}, 100]}}|} ];
  is true [ {|{"$set": {"o.x": {"$multiply": ["$a", 2]}}}|}; {|{"$match": {"o.x": {"$gt": 5}, "o.y": 3}}|}; count ];
  is true [ {|{"$replaceRoot": {"newRoot": "$o"}}|}; count ];
  is false [ {|{"$set": {"x": "$$ROOT"}}|}; {|{"$group": {"_id": "$x"}}|} ];
  let is what expected asked = Hunt_unit.check what (reads_only_fields asked = expected) in
  is "a distinct" true (Option.get (of_values (path "a.b")));
  let is_number json expected = is json expected (of_test (Matcher.test (Matcher.compile (Ejson.of_string json)))) in
  is_number {|{"a": 5}|} true;
  is_number {|{"a": {"$bitsAllSet": 5}}|} false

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
