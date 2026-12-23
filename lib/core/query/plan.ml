type range = { lo : string; hi : string option }
type run = { prefix : int; ranges : range list }
type value = { turned : bool; within : range list }
type 'i source = Records | Entries of 'i
type 'i scan = { source : 'i source; runs : run list; points : bool; values : value list; backwards : bool; once : bool }

type 'i t = {
  scans : 'i scan list;
  merged : bool;
  sorted : bool;
  loose : bool;
  exact : bool;
  whole : bool;
  instead : (int * 'i t) option;
}

type about = { spec : Key.spec; arrays : int list; cut : bool }
type costs = { lying : int; fetched : int; placed : int; sorted : int }

type 'i collection = {
  indexes : 'i list;
  about : 'i -> about;
  by_id : bool;
  long_ids : bool;
  ties_by_id : bool;
  as_inserted : bool;
  documents : int;
  estimate : 'i scan -> int;
  costs : costs;
}

let successor = Key_codec.successor
let everything = { lo = ""; hi = None }
let is_everything scan = match scan.runs with [ { ranges = [ { lo = ""; hi = None } ]; _ } ] -> true | _ -> false
let point e = { lo = e; hi = successor e }
let range r = { lo = Bounds.lo r; hi = Bounds.hi r }

(* ---- the fields of an index --------------------------------------------------------------------------- *)

type column = { field : Key.field; arrays : int }

(* Whether one entry of the index has to meet both: there is no array on the way to both fields, or they are asked of the same
   element. *)
let together ((x : Facts.t), a) ((y : Facts.t), b) =
  let rec common n (p : Path.t) (q : Path.t) =
    if not (String.equal p.name q.name) then n else match (p.rest, q.rest) with Some p, Some q -> common (n + 1) p q | _ -> n + 1
  in
  let arrays = if a.arrays land b.arrays = 0 then 0 else a.arrays land ((1 lsl common 0 a.field.path b.field.path) - 1) in
  arrays = 0 || arrays < 1 lsl List.fold_left (fun n ((names, _) as e) -> if List.mem e y.elements then max n names else n) 0 x.elements

(* A number in a path can lead to an element that is an array, which is one value in an index and several in a selector. And
   where only some elements have the field, the others have no entry, neither then nor in a sparse index. *)
let doubtful ~sparse column ranges =
  let rec numbered (p : Path.t) = p.index >= 0 || Option.fold ~none:false ~some:numbered p.rest in
  let rec last (p : Path.t) = match p.rest with None -> 1 | Some rest -> 2 * last rest in
  let numbered = numbered column.field.path in
  column.arrays <> 0 && ((numbered && column.arrays land last column.field.path <> 0) || ((numbered || sparse) && Bounds.includes ranges Null))

(* What is asked of a column, and by which facts: all of them, unless it is arrays that they go into. Then several entries can
   meet them, and only one of them may narrow the search. [taken] is for the columns before. *)
let constrain ~sparse taken facts column =
  let possible (f : Facts.t) =
    if not (String.equal f.name column.field.name) then None
    else
      let inside = List.fold_left (fun n (names, _) -> max n names) 0 f.elements in
      match Bounds.of_condition ~arrays:(column.arrays lsr inside <> 0) f.condition with
      | Some (ranges, exact) when (not (doubtful ~sparse column ranges)) && List.for_all (together (f, column)) taken -> Some (f, ranges, exact)
      | _ -> None
  in
  let size (_, ranges, _) = List.fold_left (fun n -> function Bounds.Point _ -> n + 1 | Between _ -> n + 1000) 0 ranges in
  let add (ranges, all) (f, more, exact) =
    if List.for_all (fun (g, _) -> together (f, column) (g, column)) all then (Bounds.intersect ranges more, (f, exact) :: all) else (ranges, all)
  in
  match List.stable_sort (fun a b -> Int.compare (size a) (size b)) (List.filter_map possible facts) with
  | [] -> None
  | (f, ranges, exact) :: more -> Some (List.fold_left add (ranges, [ (f, exact) ]) more)

(* ---- what an index can do for a selector ----------------------------------------------------------------- *)

(* [leads]: the runs begin with its points *)
type known = Anything | One of string | Points of { leads : bool } | Within

type 'i candidate = {
  scan : 'i scan;
  columns : (column * known) list;
  ones : int;  (** the bytes of the values that are known at the beginning of all keys *)
  in_order : column -> bool;  (** whether the entries that are found have all that the documents have there; a sparse index leaves some of it out *)
  narrow : bool;  (** it does not go through all there is *)
  certain : bool;  (** hardly more than one document for each run *)
  exact : bool;  (** the ranges say all that the selector does *)
}

let most_points = 200

(* [given]: what is said of every document in the index already *)
let candidate (facts, all) source { spec; arrays; cut } ~partly ~given =
  let rec bounds taken = function
    | [] -> []
    | column :: rest -> (
      match constrain ~sparse:spec.sparse taken facts column with
      | None -> (column, None) :: bounds taken rest
      | Some (_, by) as found -> (column, found) :: bounds (List.map (fun (f, _) -> (f, column)) by @ taken) rest)
  in
  let bounds = bounds [] (List.map2 (fun field arrays -> { field; arrays }) spec.fields arrays) in
  let oriented (column, _) ranges = if column.field.down then Bounds.turned ranges else ranges in
  let inside prefix r = { lo = prefix ^ Bounds.lo r; hi = (match Bounds.hi r with Some hi -> Some (prefix ^ hi) | None -> successor prefix) } in
  (* the runs, and how many columns they are about *)
  let rec lead prefixes n = function
    | ((_, Some (ranges, _)) as bound) :: rest when Bounds.points ranges && (n = 0 || List.length ranges * List.length prefixes <= most_points) ->
      let values = List.map Bounds.lo (oriented bound ranges) in
      lead (List.concat_map (fun prefix -> List.map (fun v -> prefix ^ v) values) prefixes) (n + 1) rest
    | ((_, Some (ranges, _)) as bound) :: _ ->
      (List.map (fun p -> { prefix = String.length p; ranges = List.map (inside p) (oriented bound ranges) }) prefixes, n, n + 1)
    | _ -> (List.map (fun p -> { prefix = String.length p; ranges = [ point p ] }) prefixes, n, n)
  in
  let runs, leading, led = lead [ "" ] 0 bounds in
  let value i ((column, found) as bound) =
    let ranges = match found with Some (ranges, _) when i >= led -> oriented bound ranges | _ -> [] in
    { turned = column.field.down; within = List.map range ranges }
  in
  let nothing = List.exists (function _, Some ([], _) -> true | _ -> false) bounds in
  let values = if List.exists Option.is_some (List.filteri (fun i _ -> i >= led) (List.map snd bounds)) then List.mapi value bounds else [] in
  let known i (column, found) =
    ( column,
      match found with
      | None -> Anything
      | Some ([ Bounds.Point e ], _) -> One e
      | Some (ranges, _) when Bounds.points ranges -> Points { leads = i < leading }
      | Some _ -> Within )
  in
  let columns = List.mapi known bounds in
  let taken = List.concat_map (function column, Some (_, by) -> List.map (fun (f, exact) -> (f, exact, column)) by | _, None -> []) bounds in
  let rec ones n = function (_, Some ([ Bounds.Point e ], _)) :: rest -> ones (n + String.length e) rest | _ -> n in
  let anywhere (f : Facts.t) column = List.for_all (fun (g, _, other) -> together (f, column) (g, other)) taken in
  let once = List.exists (function _, One _ -> false | c, _ -> c.arrays <> 0) columns and points = leading = List.length bounds in
  { scan = { source; runs = (if nothing then [] else runs); points; values; backwards = false; once };
    columns;
    ones = ones 0 bounds;
    in_order = (fun c -> c.arrays = 0 || ((not spec.sparse) && List.assq c columns = Anything && anywhere { name = ""; condition = Exists; elements = [] } c));
    narrow = partly || snd (List.hd bounds) <> None;
    certain = Key.is_unique spec && points;
    exact = all && (not cut) && List.for_all (fun f -> List.exists (fun (g, exact, _) -> f == g && exact) taken || given f) facts }

(* ---- the order ----------------------------------------------------------------------------------------------

   The entries of an index come in the order of its fields, and on disk then of the ids. A field of which one value is known
   takes no part. If the search has several points for the leading fields, the entries behind each are in the order of the
   fields that follow, and merging them keeps it. With arrays the first entry of a document counts: it is the one that a sort
   goes by. *)

let id_column = { field = List.hd Key.id.fields; arrays = 0 }

(* Whether to go backwards, whether more fields come behind the order, and what it is made of: the fields in the keys, with an
   empty name for one between them that does not count, and those that have one value. Where that is the same without a gap the
   keys of two indexes can be compared. *)
let follow ~merged sort columns =
  let constant name = List.find_map (function { field; arrays = 0 }, One e when field.name = name -> Some (name ^ "\000" ^ e) | _ -> None) columns in
  let passed = function _, One _ -> true | _, Points { leads } -> merged && leads | _ -> false in
  fun ~in_order ->
    let rec go turned followed sort columns =
      match (sort, columns) with
      | [], _ -> Some (turned = Some true, List.exists (function _, One _ -> false | _ -> true) columns, List.rev followed)
      | (name, _) :: sort, _ when constant name <> None -> go turned (Option.get (constant name) :: followed) sort columns
      | (name, dir) :: later, ((col, _) as column) :: rest ->
        let turn = Some (col.field.down <> (dir < 0)) in
        if name = col.field.name && in_order col && (not (passed column)) && (turned = None || turned = turn) then go turn (name :: followed) later rest
        else if passed column then go turned (if turned = None then followed else "" :: followed) sort rest
        else None
      | _ :: _, [] -> None
    in
    go None [] sort columns

(* ---- the ways to the documents -------------------------------------------------------------------------------- *)

type 'i way = {
  through : 'i scan list;
  merged : bool;
  sorted : bool;
  loose : bool;
  exact : bool;
  narrow : bool;
  sure : bool;  (** hardly more than one document *)
  order : string list;  (** see {!follow} *)
  width : int;  (** how many fields the index has *)
}

(* runs that need not be merged are one *)
let joined c = { c.scan with runs = [ { prefix = c.ones; ranges = List.concat_map (fun r -> r.ranges) c.scan.runs } ] }

let way t sort (c : _ candidate) =
  let one_place = match c.scan.source with Records -> not c.narrow | Entries _ -> List.for_all (function _, One _ -> true | _ -> false) c.columns in
  let one = c.certain && List.compare_length_with c.scan.runs 1 <= 0 in
  { through = [ joined c ]; merged = false; sorted = one || (sort = [] && ((not t.as_inserted) || one_place)); loose = false; exact = c.exact;
    narrow = c.narrow; sure = c.certain; order = []; width = List.length c.columns }

let ordered t ~cut sort c =
  let turned scan = function
    | true -> { scan with backwards = true; runs = List.rev_map (fun r -> { r with ranges = List.rev r.ranges }) scan.runs }
    | false -> scan
  in
  let columns = if (not t.ties_by_id) || List.exists (fun (col, _) -> col.field.name = "_id") c.columns then c.columns else c.columns @ [ (id_column, Anything) ] in
  let through scan ~merged (turn, loose, order) = { (way t sort c) with through = [ turned scan turn ]; merged; sorted = true; loose; order } in
  if cut then None
  else
    match follow ~merged:false sort columns ~in_order:c.in_order with
    | Some found -> Some (through (joined c) ~merged:false found)
    | None -> Option.map (through c.scan ~merged:true) (follow ~merged:true sort columns ~in_order:c.in_order)

(* ---- what they cost ----------------------------------------------------------------------------------------------- *)

(* A condition on a later field of an index is thought to leave one entry in four. *)
let cost t sort ~reading ~wanted ~sorting way =
  let enough = if way.exact && way.sorted then wanted else max_int in
  let of_scan scan =
    let asked = List.fold_left (fun n v -> if v.within = [] then n else n + 2) 0 scan.values in
    let n = t.estimate scan in
    let passing = Int.min ((n lsr asked) + 1) enough in
    let steps = Int.min n (passing lsl asked) in
    let read =
      match scan.source with
      | Records -> steps * t.costs.lying
      | Entries _ -> (steps * if asked = 0 then 1 else 2) + if reading || not way.exact then passing * t.costs.fetched else 0
    in
    let arranged = if way.sorted || not sorting then 0 else if sort <> [] then t.costs.sorted else if reading then t.costs.placed else 0 in
    read + (passing * arranged)
  in
  List.fold_left (fun n scan -> n + of_scan scan) 0 way.through

(* The costs are estimates. If they are about the same, it is the index with fewer fields. *)
let least cost = function
  | [] -> None
  | [ way ] -> Some way
  | first :: more ->
    let better (a, n) (b, m) = if a.width < b.width then n <= m + (m / 8) else if a.width = b.width then n < m else n + (n / 8) < m in
    let less a b = let b = (b, cost b) in if better b a then b else a in
    Some (fst (List.fold_left less (first, cost first) more))

(* ---- choosing --------------------------------------------------------------------------------------------------- *)

let has_all facts (spec : Key.spec) =
  (not spec.hidden)
  && (match spec.kind with Ordered | Hashed -> true | Sphere | Plane | Wildcard -> false)
  && ((not spec.sparse) || List.exists (fun (f : Key.field) -> Facts.implied facts (Field (f.name, Exists))) spec.fields)
  && match spec.partial with None -> true | Some (_, filter) -> Facts.implied facts (Matcher.node filter)

(* what is said of each document in it, so that nobody has to ask again *)
let given (spec : Key.spec) =
  match spec with
  | { partial = Some (_, filter); _ } ->
    let known, _ = Facts.of_nodes (Facts.conjuncts (Matcher.node filter)) in
    fun (f : Facts.t) -> f.elements = [] && Facts.implied known (Field (f.name, f.condition))
  | { sparse = true; fields = [ only ]; _ } -> fun f -> f.elements = [] && f.condition = Exists && String.equal f.name only.name
  | _ -> fun _ -> false

(* The ways that there are, unsorted ones and sorted ones. Going through all documents is the last. *)
let rec ways t cost sort nodes =
  let (facts, _) as said = Facts.of_nodes nodes in
  let of_index i =
    let { spec; cut; _ } as about = t.about i in
    let partly = spec.sparse || spec.partial <> None and first = (List.hd spec.fields).name in
    let helps = partly || List.exists (fun (f : Facts.t) -> String.equal f.name first) facts || List.mem_assoc first sort in
    if helps && has_all facts spec then Some (candidate said (Entries i) about ~partly ~given:(given spec), cut || t.long_ids) else None
  in
  let records = candidate (if t.by_id then said else ([], nodes = [])) Records { spec = Key.id; arrays = [ 0 ]; cut = t.long_ids } ~partly:false ~given:(fun _ -> false) in
  let all = if records.certain then [] else List.filter_map of_index t.indexes in
  let plain = List.filter_map (fun ((c : _ candidate), _) -> if c.narrow then Some (way t sort c) else None) all in
  let in_order = if sort = [] then [] else List.filter_map (fun (c, cut) -> ordered t ~cut sort c) (if t.by_id then (records, t.long_ids) :: all else all) in
  let either = List.filter_map (function Matcher.Or l as node when not records.certain -> branches t cost sort l (List.filter (( != ) node) nodes) | _ -> None) nodes in
  (plain @ List.map fst either @ [ way t sort records ], in_order @ List.filter_map snd either)

(* an [$or] of which every branch has an index; what stands beside it holds for each of them *)
and branches t cost sort l others =
  let beside = List.filter (function Matcher.Or _ -> false | _ -> true) others in
  let alone = List.compare_lengths beside others = 0 in
  let all ways ~sorted =
    { through = List.concat_map (fun w -> List.map (fun s -> { s with once = true }) w.through) ways; merged = sorted; sorted = sorted || (sort = [] && not t.as_inserted);
      loose = true; exact = alone && List.for_all (fun (w : _ way) -> w.exact) ways; narrow = true; sure = List.for_all (fun w -> w.sure) ways; order = []; width = 1 }
  in
  let least ways = least (cost ~sorting:false) (List.filter (fun w -> w.narrow) ways) in
  let each = List.map (fun branch -> ways t cost sort (Facts.conjuncts branch @ beside)) l in
  let plain = List.map (fun (plain, _) -> least plain) each in
  if l = [] || List.exists Option.is_none plain then None
  else
    let alike a b = a.order = b.order && (not (List.mem "" a.order)) && (List.hd a.through).backwards = (List.hd b.through).backwards in
    let merged =
      match if sort = [] then [] else List.map (fun (_, in_order) -> least in_order) each with
      | Some first :: more when List.for_all (function Some w -> alike first w | None -> false) more ->
        Some (all (first :: List.filter_map Fun.id more) ~sorted:true)
      | _ -> None
    in
    Some (all (List.filter_map Fun.id plain) ~sorted:false, merged)

(* Few documents are found through any index: that is what is expected of one, and no loss. *)
let few = 1000

let search t nodes sort ~reading ~wanted =
  let plan ?instead (w : _ way) =
    { scans = w.through; merged = w.merged; sorted = w.sorted; loose = w.loose; exact = w.exact; whole = nodes <> [] && not w.narrow; instead }
  in
  let cost = cost t sort ~reading ~wanted in
  let plain, in_order = ways t cost sort nodes in
  let narrow = List.filter (fun w -> w.narrow) plain in
  let plain = if narrow <> [] && t.documents < few then narrow else plain in
  (* No other way reads fewer documents. Only if nearly all are wanted it is faster to take them as they lie. *)
  let perfect (w : _ way) =
    w.exact && w.sorted && w.narrow && List.for_all (fun s -> s.values = []) w.through && (sort <> [] || wanted < max_int || not reading)
  in
  match List.find_opt (fun w -> w.sure || perfect w) (in_order @ plain) with
  | Some w -> plan w
  | None -> (
    let total = cost ~sorting:true in
    let best = Option.get (least total plain) in
    match least total in_order with
    | None -> plan best
    | Some w ->
      let most = total best in
      if total w <= most then plan w
      (* if enough of them are found soon along the order, that is faster *)
      else if wanted < most / t.costs.fetched then plan w ~instead:(most / t.costs.fetched, plan best)
      else plan best)

let choose t selector order ~reading ~wanted =
  let nodes = Facts.conjuncts (Matcher.simplified selector) and sort = Sorter.fields order in
  let of_records ranges ~points ~backwards ~exact ~whole =
    { scans = [ { source = Records; runs = [ { prefix = 0; ranges } ]; points; values = []; backwards; once = false } ];
      merged = false; sorted = true; loose = false; exact; whole; instead = None }
  in
  match nodes with
  (* the most frequent query of all, which needs no thought *)
  | [ Field ("_id", Eq v) ] when t.by_id && (match v with Array _ -> false | _ -> true) && not (Sorter.natural order) -> of_records [ point (Key_codec.encode v) ] ~points:true ~backwards:false ~exact:true ~whole:false
  (* no document meets it *)
  | [ Or [] ] -> of_records [] ~points:true ~backwards:false ~exact:true ~whole:false
  | _ when Sorter.natural order || (nodes = [] && sort = []) ->
    of_records [ everything ] ~points:false ~backwards:(Sorter.backwards order) ~exact:(nodes = []) ~whole:(nodes <> [])
  | _ -> search t nodes sort ~reading ~wanted

let explain t { scans; merged; _ } : Bson.t =
  let stage scan : Bson.t =
    let direction : Bson.t = String (if scan.backwards then "backward" else "forward") in
    match scan.source with
    | Records when is_everything scan -> Document [ ("stage", String "COLLSCAN"); ("direction", direction) ]
    | Records -> Document [ ("stage", String "IDHACK") ]
    | Entries i ->
      let { spec; arrays; _ } = t.about i in
      Document
        [ ("stage", String "IXSCAN"); ("keyPattern", spec.keys); ("indexName", String spec.name); ("isMultiKey", Bool (List.exists (( <> ) 0) arrays));
          ("isUnique", Bool (Key.is_unique spec)); ("isSparse", Bool spec.sparse); ("isPartial", Bool (spec.partial <> None)); ("direction", direction) ]
  in
  match scans with
  | [ s ] -> stage s
  | l -> Document [ ("stage", String (if merged then "SORT_MERGE" else "OR")); ("inputStages", Array (List.map stage l)) ]
