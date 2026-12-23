type range = { lo : string; hi : string option }
type run = { prefix : int; ranges : range list }
type 'i source = Records | Entries of 'i
type 'i scan = { source : 'i source; runs : run list; backwards : bool }
type 'i t = { scans : 'i scan list; sorted : bool; loose : bool; exact : bool; whole : bool }
type facts = { spec : Key.spec; multikey : bool; cut : bool }

type 'i collection = {
  indexes : 'i list;
  facts : 'i -> facts;
  long_ids : bool;
  by_insertion : bool;
  count : 'i scan -> most:int -> int;
}

(* ---- ranges of keys --------------------------------------------------------------------------------- *)

let successor = Key_codec.successor
let everything = { lo = ""; hi = None }

(* what begins with this: no encoding begins another, so that is one value *)
let point e = { lo = e; hi = successor e }
let is_point r = r.hi <> None && Option.equal String.equal r.hi (successor r.lo)
let before a b = match (a, b) with _, None -> true | None, _ -> false | Some a, Some b -> String.compare a b <= 0
let least a b = if before a b then a else b
let not_empty r = match r.hi with None -> true | Some hi -> String.compare r.lo hi < 0

let union ranges =
  let rec join = function
    | a :: b :: rest when before (Some b.lo) a.hi && a.hi <> Some b.lo -> join ({ a with hi = (if before a.hi b.hi then b.hi else a.hi) } :: rest)
    | a :: rest -> a :: join rest
    | [] -> []
  in
  let in_order a b = match String.compare a.lo b.lo with 0 -> if a.hi = b.hi then 0 else if before a.hi b.hi then -1 else 1 | c -> c in
  match ranges with [] | [ _ ] -> ranges | _ -> join (List.sort_uniq in_order ranges)

let intersect a b = List.concat_map (fun x -> List.filter not_empty (List.map (fun y -> { lo = max x.lo y.lo; hi = least x.hi y.hi }) b)) a

(* the same values in an index that has them the other way round *)
let turn r =
  { lo = (match r.hi with None -> "" | Some hi -> Option.value ~default:"" (successor (Key_codec.complement hi)));
    hi = successor (Key_codec.complement r.lo) }

let under prefix r = { lo = prefix ^ r.lo; hi = (match r.hi with Some hi -> Some (prefix ^ hi) | None -> successor prefix) }

(* ---- the values a condition allows -------------------------------------------------------------------- *)

let rank v = Bson.type_rank v
let min_rank = rank Min_key
let array_rank = rank (Array [])
let max_rank = rank Max_key

(* All that can be met by the entry of a value, or of an element of an array. [None] if an index cannot say. *)
let rec allowed (c : Matcher.condition) =
  let compared v ~below ~with_it =
    let rank = rank v and e = Key_codec.encode v in
    if rank = array_rank || rank = min_rank || rank = max_rank then None
    else if e = Key_codec.nan || rank = 1 then Some (if with_it then [ point e ] else [])
    else
      let bracket = Key_codec.bracket rank in
      (* NaN is the first of the numbers and in no range of them *)
      let first = if rank = 2 then Option.get (successor Key_codec.nan) else bracket in
      let after = successor e in
      let range =
        if below then { lo = first; hi = (if with_it then after else Some e) } else { lo = (if with_it then e else Option.get after); hi = successor bracket }
      in
      Some (if not_empty range then [ range ] else [])
  in
  match c with
  (* its first element has an entry; as an element itself, it has one of its own *)
  | Eq (Array l as v) -> Some (union [ point (Key_codec.encode v); point (Key_codec.encode (match l with [] -> Path.empty | first :: _ -> first)) ])
  | Eq v -> Some [ point (Key_codec.encode v) ]
  | Lt v -> compared v ~below:true ~with_it:false
  | Lte v -> compared v ~below:true ~with_it:true
  | Gt v -> compared v ~below:false ~with_it:false
  | Gte v -> compared v ~below:false ~with_it:true
  | In (vs, patterns) ->
    let ranges = List.map allowed (List.map (fun v -> Matcher.Eq v) (Array.to_list vs) @ List.map (fun p -> Matcher.Regex p) patterns) in
    if List.for_all Option.is_some ranges then Some (union (List.concat_map Option.get ranges)) else None
  | Regex p ->
    Option.map
      (fun prefix ->
        let pattern, options = Pattern.source p in
        let e = Key_codec.encode (String prefix) in
        let e = String.sub e 0 (String.length e - 2) in
        (* not a point: many values begin like this *)
        [ { (point e) with lo = e ^ "\000" }; point (Key_codec.encode (Regex { pattern; options })) ])
      (Pattern.prefix p)
  | Never -> Some []
  | Exists | Type _ | Size _ | Mod _ | Bits _ | Not _ | Element _ | Place _ -> None

(* whether these are all that meet it *)
let exactly : Matcher.condition -> bool = function
  | Eq v -> rank v <> array_rank
  | In (vs, []) -> not (Array.exists (fun v -> rank v = array_rank) vs)
  | Lt _ | Lte _ | Gt _ | Gte _ | Never -> true
  | _ -> false

let null = Key_codec.encode Null
let holds_null ranges = List.exists (fun r -> String.compare r.lo null <= 0 && not (before r.hi (Some null))) ranges
let present c = match (c : Matcher.condition) with Exists -> true | c -> ( match allowed c with Some r -> not (holds_null r) | None -> false)

(* the conditions that all have to hold, by field *)
let rec conjuncts (node : Matcher.node) = match node with And l -> List.concat_map conjuncts l | n -> [ n ]
let on name nodes = List.filter_map (function Matcher.Field (n, c) when String.equal n name -> Some c | _ -> None) nodes

(* whether a document that matches is sure to be in a partial index *)
let implied nodes (filter : Matcher.t) =
  let within a b = match (allowed a, allowed b) with Some a, Some b -> union (intersect a b) = a | _ -> false in
  let holds : Matcher.node -> bool = function
    | Field (name, Exists) -> List.exists present (on name nodes)
    | Field (name, c) ->
      List.exists
        (fun given -> (exactly c && within given c) || match given with Matcher.Eq v when v <> Null -> Matcher.holds [ c ] v | _ -> false)
        (on name nodes)
    | _ -> false
  in
  List.for_all holds (conjuncts (Matcher.node filter))

(* ---- one index ----------------------------------------------------------------------------------------- *)

type constraints = Points of string list | Ranges of range list

let free = Ranges [ everything ]
let rec has_number = function None -> false | Some (p : Path.t) -> p.index >= 0 || has_number p.rest
let rec ends_in_number (p : Path.t) = match p.rest with None -> p.index >= 0 | Some rest -> ends_in_number rest

(* Each element of an array has an entry of its own, so two conditions can be met by two entries, and only one of them may
   narrow the search. An array that a number names at the end of a path has one entry for all of it. An element without the
   field has none if the index is sparse, nor if a number in the path names another element. *)
let constrain { spec; multikey; _ } (field : Key.field) nodes =
  let rest = field.path.rest in
  let whole = multikey && Option.fold ~none:false ~some:ends_in_number rest in
  let sure ranges = not (multikey && (spec.sparse || has_number rest) && holds_null ranges) in
  match if whole then [] else List.filter sure (List.filter_map allowed (on field.name nodes)) with
  | [] -> free
  | first :: more ->
    let size l = List.fold_left (fun n r -> n + if is_point r then 1 else 1000) 0 l in
    let ranges =
      if multikey then List.fold_left (fun a b -> if size b < size a then b else a) first more else union (List.fold_left intersect first more)
    in
    if List.for_all is_point ranges then Points (List.map (fun r -> r.lo) ranges) else Ranges ranges

type 'i candidate = {
  about : facts;
  scan : 'i scan;
  fixed : (string * bool) list;  (* the leading fields with nothing but points, and whether that is one *)
  bounded : int;  (* how many fields narrow the search *)
  certain : bool;  (* unique, and all its fields known *)
  complete : bool;  (* the ranges say all that the selector does *)
  ties : bool;  (* once it is in order: whether there are more fields than the order has *)
}

let most_points = 200

let candidate nodes source ({ spec; multikey; _ } as about) =
  let conditions seen (f : Key.field) =
    (* two fields inside of one array: an entry has them of the same element, and the selector need not *)
    if multikey && List.exists (fun (g : Key.field) -> g.path.name = f.path.name) seen then free else constrain about f nodes
  in
  let rec go prefixes fixed seen (fields : Key.field list) =
    let behind ranges = List.map (fun p -> { prefix = String.length p; ranges = List.map (under p) ranges }) prefixes in
    match fields with
    | [] -> (behind [ everything ], fixed, List.length fixed, true)
    | f :: rest -> (
      match conditions seen f with
      | c when c == free -> (behind [ everything ], fixed, List.length fixed, false)
      | Points l when fixed = [] || List.length l * List.length prefixes <= most_points ->
        let l = if f.down then List.rev_map Key_codec.complement l else l in
        go (List.concat_map (fun p -> List.map (( ^ ) p) l) prefixes) ((f.name, List.compare_length_with l 1 = 0) :: fixed) (f :: seen) rest
      | c ->
        let l = match c with Points l -> List.map point l | Ranges l -> l in
        (behind (if f.down then List.rev_map turn l else l), fixed, List.length fixed + 1, false))
  in
  let runs, fixed, bounded, all = go [ "" ] [] [] spec.fields in
  let narrowed name = List.exists (fun (f : Key.field) -> String.equal f.name name) (List.filteri (fun i _ -> i < bounded) spec.fields) in
  let said = function Matcher.Field (name, c) -> exactly c && allowed c <> None && narrowed name | And [] -> true | _ -> false in
  { about; scan = { source; runs; backwards = false }; fixed; bounded; certain = (spec.unique || source = Records) && all; complete = (not multikey) && List.for_all said nodes; ties = false }

(* one range after the other, where nothing has to be merged *)
let flat c = { c with scan = { c.scan with runs = [ { prefix = 0; ranges = List.concat_map (fun r -> r.ranges) c.scan.runs } ] } }

(* ---- the order -----------------------------------------------------------------------------------------

   The entries of an index come in the order of its fields, and on disk then of the ids. A field that is known to have one value
   takes no part. If the search has several points for the leading fields, the entries behind each are in the order of the fields
   that follow, and merging them keeps it. *)

(* if the entries are in this order: whether they have to be read backwards, and whether other fields order those that are equal *)
let follow ~fields ~fixed ~merged sort =
  let one name = List.assoc_opt name fixed = Some true in
  let passed name = one name || (merged && List.mem_assoc name fixed) in
  let rec go turned sort fields =
    match (sort, fields) with
    | [], _ -> Some (turned = Some true, not (List.for_all (fun (name, _) -> one name) fields))
    | (name, _) :: sort, _ when one name -> go turned sort fields
    | (name, _) :: _, (f, _) :: fields when name <> f || (merged && List.mem_assoc f fixed) -> if passed f then go turned sort fields else None
    | (_, dir) :: sort, (_, down) :: fields ->
      let turn = down <> (dir < 0) in
      if turned = None || turned = Some turn then go (Some turn) sort fields else None
    | _ :: _, [] -> None
  in
  go None sort fields

(* the entries of one key alone are in the order of insertion *)
let has_one_key c = List.compare_lengths c.fixed c.about.spec.fields = 0 && List.for_all snd c.fixed

(* the candidate as it has to be read to give the documents in this order *)
let in_order t sort c =
  let { spec; multikey; cut } = c.about in
  let fields = List.map (fun (f : Key.field) -> (f.name, f.down)) spec.fields in
  let fields = if t.by_insertion || List.mem_assoc "_id" fields then fields else fields @ [ ("_id", false) ] in
  let turn_round scan = { scan with backwards = true; runs = List.rev_map (fun r -> { r with ranges = List.rev r.ranges }) scan.runs } in
  let read c (backwards, ties) = { c with scan = (if backwards then turn_round c.scan else c.scan); ties } in
  if sort = [] then if t.by_insertion && (has_one_key c || (c.scan.source = Records && c.bounded = 0)) then Some (flat c) else None
  else if multikey || cut || t.long_ids then None
  else
    match follow ~fields ~fixed:c.fixed ~merged:false sort with
    | Some way -> Some (read (flat c) way)
    | None -> Option.map (read c) (follow ~fields ~fixed:c.fixed ~merged:true sort)

(* ---- choosing ------------------------------------------------------------------------------------------- *)

(* An index has to have all documents that match, and it is of no use if nothing is asked of its first field, unless the order
   begins with that. *)
let usable nodes sort { spec; _ } =
  let first name = String.equal (List.hd spec.fields).name name in
  (match spec.kind with Ordered | Hashed -> true | Sphere | Plane | Wildcard -> false)
  && (List.exists (function Matcher.Field (name, _) -> first name | _ -> false) nodes || match sort with Some ((name, _) :: _) -> first name | _ -> false)
  && ((not spec.sparse) || List.exists (fun (f : Key.field) -> List.exists present (on f.name nodes)) spec.fields)
  && match spec.partial with None -> true | Some (_, filter) -> implied nodes filter

let plan ~sorted c = Some { scans = [ c.scan ]; sorted; loose = c.ties; exact = c.complete; whole = c.bounded = 0 }

(* so many that it is not worth to count on *)
let many = 10_000

(* the one with the fewest entries: counting goes on only until one of them has no more *)
let race count candidates =
  let better (n, c) (m, d) = if m < n || (m = n && d.bounded > c.bounded) then (m, d) else (n, c) in
  let rec go most =
    let counted = List.map (fun c -> (count c.scan ~most, c)) candidates in
    let n, c = List.fold_left better (List.hd counted) (List.tl counted) in
    if n < most || most >= many then (n, c) else go (most * 10)
  in
  go 100

let ids = { spec = Key.id; multikey = false; cut = false }

(* [sort] is [None] if it does not matter *)
let rec search t nodes sort ~wanted =
  let of_index i = let facts = t.facts i in if usable nodes sort facts then Some (candidate nodes (Entries i) facts) else None in
  let by_id = if usable nodes sort ids || (t.by_insertion && sort = Some []) then [ candidate nodes Records ids ] else [] in
  let all = match by_id with [ { certain = true; _ } ] -> by_id | _ -> by_id @ List.filter_map of_index t.indexes in
  let bounded, others = List.partition (fun c -> c.bounded > 0) all in
  let in_order c = Option.bind sort (fun sort -> in_order t sort c) in
  match List.find_opt (fun c -> c.certain) bounded with
  | Some c -> ( match in_order c with Some c -> plan ~sorted:true c | None -> plan ~sorted:false (flat c))
  | None -> (
    let ways = List.filter_map in_order (if bounded = [] || wanted < max_int then bounded @ others else bounded) in
    match (List.find_opt (fun c -> c.complete) ways, bounded) with
    (* it has no more entries than documents match *)
    | (Some _ as c), _ -> Option.bind c (plan ~sorted:true)
    | None, [] -> (
      match branches t nodes with
      | Some scans -> Some { scans; sorted = false; loose = false; exact = false; whole = false }
      | None -> Option.bind (List.nth_opt ways 0) (plan ~sorted:true))
    | None, _ -> (
      match ((match List.filter (fun c -> c.complete) bounded with [] -> bounded | c :: _ -> [ c ]), ways) with
      | [ c ], [] -> plan ~sorted:false (flat c)
      | candidates, _ -> (
        let n, c = race t.count (List.map flat candidates) in
        let has_at_most most c = t.count c.scan ~most:(most + 1) <= most in
        (* If those that match are spread evenly, enough of them are found soon along the order. *)
        let soon c = wanted < n && (n >= many || has_at_most (n * Int.min 100 (n / wanted / 4)) c) in
        match List.find_opt (fun c -> has_at_most (2 * n) c || soon c) ways with
        | Some c -> plan ~sorted:true c
        | None -> plan ~sorted:false c)))

(* an [$or] of which every branch has an index *)
and branches t nodes =
  let each branch =
    match search t (conjuncts branch) None ~wanted:max_int with Some { scans; whole = false; _ } -> Some scans | _ -> None
  in
  let all = function
    | Matcher.Or l ->
      let found = List.map each l in
      if List.for_all Option.is_some found then Some (List.concat_map Option.get found) else None
    | _ -> None
  in
  List.find_map all nodes

let choose t selector order ~wanted =
  let nodes = conjuncts (Matcher.node selector) and sort = Sorter.fields order in
  let records range ~backwards ~sorted ~exact =
    { scans = [ { source = Records; runs = [ { prefix = 0; ranges = [ range ] } ]; backwards } ];
      sorted; loose = false; exact; whole = nodes <> [] && not (is_point range) }
  in
  match nodes with
  (* the most frequent query of all, which needs no thought *)
  | [ Field ("_id", Eq v) ] when rank v <> array_rank -> records (point (Key_codec.encode v)) ~backwards:false ~sorted:true ~exact:true
  | _ when Sorter.backwards order || (nodes = [] && sort = []) -> records everything ~backwards:(Sorter.backwards order) ~sorted:true ~exact:(nodes = [])
  | _ -> (
    match search t nodes (Some sort) ~wanted with
    | Some p -> { p with whole = p.whole && nodes <> [] }
    | None -> records everything ~backwards:false ~sorted:(sort = []) ~exact:false)

let is_everything scan = match scan.runs with [ { ranges = [ { lo = ""; hi = None } ]; _ } ] -> true | _ -> false

let explain t { scans; _ } : Bson.t =
  let stage scan : Bson.t =
    let direction : Bson.t = String (if scan.backwards then "backward" else "forward") in
    match scan.source with
    | Records when is_everything scan -> Document [ ("stage", String "COLLSCAN"); ("direction", direction) ]
    | Records -> Document [ ("stage", String "IDHACK") ]
    | Entries i ->
      let { spec; multikey; _ } = t.facts i in
      Document [ ("stage", String "IXSCAN"); ("keyPattern", spec.keys); ("indexName", String spec.name); ("isMultiKey", Bool multikey); ("direction", direction) ]
  in
  match scans with [ s ] -> stage s | l -> Document [ ("stage", String "OR"); ("inputStages", Array (List.map stage l)) ]
