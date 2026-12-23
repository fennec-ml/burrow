type t = { name : string; condition : Selector.condition; elements : (int * int) list }

let rec conjuncts (node : Selector.node) =
  match node with
  | And l -> List.concat_map conjuncts l
  | Or [ n ] -> conjuncts n
  | Doc ({ known = Some n; _ } as doc) -> Selector.Doc { doc with known = None } :: conjuncts n
  | n -> [ n ]

let of_nodes nodes =
  let made = ref 0 and all = ref true in
  let rec fact name elements (c : Selector.condition) =
    match c with
    | Element { inner; _ } -> (
      incr made;
      all := false;
      let elements = (List.length (String.split_on_char '.' name), !made) :: elements in
      match inner with
      (* of an array in the array an index has the whole, and nothing by what is in it *)
      | Itself l -> List.concat_map (function Selector.Element _ -> [] | c -> fact name elements c) l
      | Within test -> within name elements test)
    | condition -> [ { name; condition; elements } ]
  (* a number there means another element *)
  and within name elements (test : Selector.test) =
    match test with
    | At { path; condition; _ } when path.index < 0 -> fact (name ^ "." ^ Path.to_string path) elements condition
    | Not_all [ At { path; condition; _ } ] when path.index < 0 -> [ { name = name ^ "." ^ Path.to_string path; condition = Not [ condition ]; elements } ]
    | All l -> List.concat_map (within name elements) l
    | _ -> []
  in
  let of_node (node : Selector.node) =
    match node with
    | Field (name, c) -> fact name [] c
    | Nor [ Field (name, c) ] -> [ { name; condition = Not [ c ]; elements = [] } ]
    | _ -> all := false; []
  in
  let facts = List.concat_map of_node nodes in
  (facts, !all)

(* Where a path ends in an array, before its last name, the field is neither there nor missing, and whatever is said not to be
   there is not. To an expression there is an array then. *)
let ends_early { name; elements; _ } = List.length (String.split_on_char '.' name) > 1 + List.fold_left (fun n (names, _) -> max n names) 0 elements

let implies ?collation ({ condition; _ } as fact) (wanted : Selector.condition) =
  let given, by = Selector.written condition in
  (* a value that is the same as another to a collation is so only to who compares by it as well *)
  let alike = Option.is_none by || Collation.same by (snd (Selector.written wanted)) in
  let is_met v = alike && v <> Bson.Null && Selector.holds [ wanted ] v in
  match (given, wanted) with
  | (Not _ | Beyond _), Exists when ends_early fact -> false
  | _, Exists -> not (Selector.missing given)
  | Type given, Type wanted -> List.for_all (fun code -> List.mem code wanted) given
  (* 0 is equal to numbers of other types *)
  | _, Type _ -> false
  | Eq v, _ -> is_met v
  | In (values, []), _ when Array.for_all is_met values -> true
  | _ -> (
    let bounds = Bounds.of_condition ?collation ~arrays:true in
    match (bounds condition, bounds wanted) with
    | Some (inner, _), Some (outer, true) -> Bounds.is_within inner outer
    | _ -> false)

let rec implied ?collation facts (node : Selector.node) =
  match node with
  | And l -> List.for_all (implied ?collation facts) l
  | Or l -> List.exists (implied ?collation facts) l
  | Field (name, wanted) -> List.exists (fun f -> String.equal f.name name && implies ?collation f wanted) facts
  | Nor _ | Text _ | Doc _ -> false
