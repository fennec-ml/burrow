open Query

type source = Records | Entries of Catalog.index
type run = { prefix : int; ranges : Store.range list }
type scan = { source : source; runs : run list; values : Scan.value list; backwards : bool; once : bool }
type t = { scans : scan list; merged : bool; sorted : bool; exact : bool; whole : bool; instead : (int * t) option }

(* ---- what a selector says for sure -------------------------------------------------------------- *)

(* What has to hold of some value at a path. [elements] are those that it is in, for all that one $elemMatch asks is asked of
   the same: how many names lead to the array, and which $elemMatch it was. *)
type fact = { name : string; condition : Matcher.condition; elements : (int * int) list }

let rec conjuncts (node : Matcher.node) = match node with And l -> List.concat_map conjuncts l | n -> [ n ]

(* and whether that is all it says *)
let facts nodes =
  let made = ref 0 and all = ref true in
  let rec fact name elements (c : Matcher.condition) =
    match c with
    | Element { inner; _ } -> (
      incr made;
      all := false;
      let elements = (List.length (String.split_on_char '.' name), !made) :: elements in
      match inner with Itself l -> List.concat_map (fact name elements) l | Within test -> within name elements test)
    | condition -> [ { name; condition; elements } ]
  (* a number means another element there *)
  and within name elements (test : Matcher.test) =
    match test with
    | At { path; condition; _ } when path.index < 0 -> fact (name ^ "." ^ Path.to_string path) elements condition
    | Not_all [ At { path; condition; _ } ] when path.index < 0 -> [ { name = name ^ "." ^ Path.to_string path; condition = Not [ condition ]; elements } ]
    | All l -> List.concat_map (within name elements) l
    | _ -> []
  in
  let of_node (node : Matcher.node) =
    match node with
    | Field (name, c) -> fact name [] c
    | Nor [ Field (name, c) ] -> [ { name; condition = Not [ c ]; elements = [] } ]
    | _ -> all := false; []
  in
  let facts = List.concat_map of_node nodes in
  (facts, !all)

(* ---- whether every document that matches is in an index -------------------------------------------- *)

let implies (given : Matcher.condition) (wanted : Matcher.condition) =
  let is_met v = v <> Bson.Null && Matcher.holds [ wanted ] v in
  match (given, wanted) with
  | _, Exists -> not (Matcher.missing given)
  | Eq v, _ -> is_met v
  | In (values, []), _ when Array.for_all is_met values -> true
  | Type given, Type wanted -> List.for_all (fun code -> List.mem code wanted) given
  | _ -> (
    match (Bounds.of_condition ~arrays:true given, Bounds.of_condition ~arrays:true wanted) with
    | Some (inner, _), Some (outer, true) -> Bounds.is_within inner outer
    | _ -> false)

let rec implied facts (filter : Matcher.node) =
  match filter with
  | And l -> List.for_all (implied facts) l
  | Or l -> List.exists (implied facts) l
  | Field (name, wanted) -> List.exists (fun f -> f.name = name && implies f.condition wanted) facts
  | Nor _ | Doc _ -> false

let has_all facts (i : Catalog.index) =
  (match i.spec.kind with Ordered | Hashed -> true | Sphere | Plane | Wildcard -> false)
  && ((not i.spec.sparse) || List.exists (fun (f : Key.field) -> implied facts (Field (f.name, Exists))) i.spec.fields)
  && match i.spec.partial with None -> true | Some (_, filter) -> implied facts (Matcher.node filter)

(* ---- the fields of an index --------------------------------------------------------------------------- *)

type column = { field : Key.field; arrays : int  (** as the catalog has it *) }

(* Whether one entry of the index has to meet both: there is no array on the way to both fields, or they are asked of the same
   element. *)
let together (x, a) (y, b) =
  let rec common n (p : Path.t) (q : Path.t) =
    if not (String.equal p.name q.name) then n else match (p.rest, q.rest) with Some p, Some q -> common (n + 1) p q | _ -> n + 1
  in
  let arrays = if a.arrays land b.arrays = 0 then 0 else a.arrays land ((1 lsl common 0 a.field.path b.field.path) - 1) in
  arrays = 0 || arrays < 1 lsl List.fold_left (fun n ((names, _) as e) -> if List.mem e y.elements then max n names else n) 0 x.elements

(* A number in a path can lead to an element that is an array, which is one value in an index and several in a selector. And a
   field that other elements lack has no entry for them. *)
let doubtful column ranges =
  let rec numbered (p : Path.t) = p.index >= 0 || Option.fold ~none:false ~some:numbered p.rest in
  let rec last (p : Path.t) = match p.rest with None -> 1 | Some rest -> 2 * last rest in
  column.arrays <> 0 && numbered column.field.path && (column.arrays land last column.field.path <> 0 || Bounds.includes ranges Null)

(* What is asked of a column, and by which facts: all of them, unless it is arrays that they go into. Then several entries can
   meet them, and only one of them may narrow the search. [taken] is for the columns before. *)
let constrain taken facts column =
  let possible f =
    if not (String.equal f.name column.field.name) then None
    else
      let inside = List.fold_left (fun n (names, _) -> max n names) 0 f.elements in
      match Bounds.of_condition ~arrays:(column.arrays lsr inside <> 0) f.condition with
      | Some (ranges, exact) when (not (doubtful column ranges)) && List.for_all (together (f, column)) taken -> Some (f, ranges, exact)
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

type candidate = {
  scan : scan;
  columns : (column * known) list;
  ones : int;  (** the bytes of the values that are known at the beginning of all keys *)
  in_order : column -> bool;  (** whether the entries that are found have all that it has for a document *)
  narrow : bool;  (** it does not go through all there is *)
  certain : bool;  (** hardly more than one document for each run *)
  exact : bool;  (** the ranges say all that the selector does *)
}

let most_points = 200

(* of a key that is too long only the beginning is kept, so a bound can say no more than that *)
let clip whole (r : Store.range) : Store.range =
  { lo = (if String.length r.lo > whole then String.sub r.lo 0 whole else r.lo);
    hi = (match r.hi with Some hi when String.length hi > whole -> Index.successor (String.sub hi 0 whole) | hi -> hi) }

(* [given]: what is said of every document in the index already *)
let candidate (facts, all) ~source ~cut ~unique ?(partly = false) ?(given = fun _ -> false) columns =
  let rec bounds taken = function
    | [] -> []
    | column :: rest -> (
      match constrain taken facts column with
      | None -> (column, None) :: bounds taken rest
      | Some (_, by) as found -> (column, found) :: bounds (List.map (fun (f, _) -> (f, column)) by @ taken) rest)
  in
  let bounds = bounds [] columns in
  let oriented (column, _) ranges = if column.field.down then Bounds.turned ranges else ranges in
  let begins prefix : Store.range = { lo = prefix; hi = Index.successor prefix } in
  let inside prefix r : Store.range = { lo = prefix ^ Bounds.lo r; hi = (match Bounds.hi r with Some hi -> Some (prefix ^ hi) | None -> Index.successor prefix) } in
  (* the runs, and how many columns they are about *)
  let rec lead prefixes n = function
    | ((_, Some (ranges, _)) as bound) :: rest when Bounds.points ranges && (n = 0 || List.length ranges * List.length prefixes <= most_points) ->
      let values = List.map Bounds.lo (oriented bound ranges) in
      lead (List.concat_map (fun prefix -> List.map (fun v -> prefix ^ v) values) prefixes) (n + 1) rest
    | ((_, Some (ranges, _)) as bound) :: _ ->
      (List.map (fun p -> { prefix = String.length p; ranges = List.map (inside p) (oriented bound ranges) }) prefixes, n, n + 1)
    | _ -> (List.map (fun p -> { prefix = String.length p; ranges = [ begins p ] }) prefixes, n, n)
  in
  let runs, leading, led = lead [ "" ] 0 bounds in
  let whole = (match source with Records -> Index.longest_id | Entries _ -> Index.longest) - Index.hash in
  let clipped = List.map (fun r -> { r with ranges = List.map (clip whole) r.ranges }) runs in
  let cut = cut || clipped <> runs in
  let value i ((column, found) as bound) : Scan.value =
    let ranges = match found with Some (ranges, _) when i >= led -> oriented bound ranges | _ -> [] in
    { turned = column.field.down; within = List.map (fun r -> { Scan.lo = Bounds.lo r; hi = Bounds.hi r }) ranges }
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
  let anywhere f column = List.for_all (fun (g, _, other) -> together (f, column) (g, other)) taken in
  { scan = { source; runs = (if nothing then [] else clipped); values; backwards = false; once = List.exists (function _, One _ -> false | c, _ -> c.arrays <> 0) columns };
    columns;
    ones = ones 0 bounds;
    in_order = (fun c -> c.arrays = 0 || (List.assq c columns = Anything && anywhere { name = ""; condition = Exists; elements = [] } c));
    narrow = partly || snd (List.hd bounds) <> None;
    certain = unique && leading = List.length bounds;
    exact = all && (not cut) && List.for_all (fun f -> List.exists (fun (g, exact, _) -> f == g && exact) taken || given f) facts }

(* ---- the order ----------------------------------------------------------------------------------------------

   The entries of an index come in the order of its fields and then of the ids. A field of which one value is known takes no
   part. If the search has several points for the leading fields, the entries behind each are in the order of the fields that
   follow, and merging them keeps it. With arrays the first entry of a document counts: it is the one that a sort goes by. *)

let id_column = { field = { name = "_id"; path = Path.parse "_id"; down = false }; arrays = 0 }

(* Whether to go backwards, and what the order is made of: the fields in the keys, with an empty name for one between them that
   does not count, and those that have one value. Where that is the same without a gap the keys of two indexes can be
   compared. *)
let follow ~merged sort c =
  let constant name = List.find_map (function { field; arrays = 0 }, One e when field.name = name -> Some (name ^ "\000" ^ e) | _ -> None) c.columns in
  let passed = function _, One _ -> true | _, Points { leads } -> merged && leads | _ -> false in
  let rec go turned followed sort columns =
    match (sort, columns) with
    | [], _ -> Some (turned = Some true, List.rev followed)
    | (name, _) :: sort, _ when constant name <> None -> go turned (Option.get (constant name) :: followed) sort columns
    | (name, dir) :: later, ((col, _) as column) :: rest ->
      let turn = Some (col.field.down <> (dir < 0)) in
      if name = col.field.name && c.in_order col && (not (passed column)) && (turned = None || turned = turn) then go turn (name :: followed) later rest
      else if passed column then go turned (if turned = None then followed else "" :: followed) sort rest
      else None
    | _ :: _, [] -> None
  in
  let columns = if List.exists (fun (col, _) -> col.field.name = "_id") c.columns then c.columns else c.columns @ [ (id_column, Anything) ] in
  go None [] sort columns

(* ---- the ways to the documents -------------------------------------------------------------------------------- *)

type way = {
  through : scan list;
  merged : bool;
  sorted : bool;
  exact : bool;
  narrow : bool;  (** it does not go through all there is *)
  sure : bool;
  order : string list;  (** see {!follow} *)
}

(* runs that need not be merged are one *)
let joined c = { c.scan with runs = [ { prefix = c.ones; ranges = List.concat_map (fun r -> r.ranges) c.scan.runs } ] }

let way ?(sorted = false) ?(merged = false) ?(order = []) (c : candidate) scan =
  { through = [ scan ]; merged; sorted; exact = c.exact; narrow = c.narrow; sure = c.certain; order }

let ordered ~cut sort c =
  let backwards scan = { scan with backwards = true; runs = List.rev_map (fun r -> { r with ranges = List.rev r.ranges }) scan.runs } in
  let turned scan = function true -> backwards scan | false -> scan in
  if cut then None
  else
    match follow ~merged:false sort c with
    | Some (turn, order) -> Some (way c (turned (joined c) turn) ~sorted:true ~order)
    | None -> Option.map (fun (turn, order) -> way c (turned c.scan turn) ~sorted:true ~merged:true ~order) (follow ~merged:true sort c)

(* ---- what they cost: in steps from one entry to the next ------------------------------------------------------- *)

let lying = 5 and fetched = 15 and sorted = 60

type sizes = { documents : int; estimate : scan -> int }

(* A condition on a later field of an index is thought to leave one entry in four. *)
let cost sizes ~reading ~sorting way =
  let of_scan scan =
    let n = sizes.estimate scan in
    match scan.source with
    | Records -> (n * lying, n)
    | Entries _ ->
      let asked = List.fold_left (fun k (v : Scan.value) -> if v.within = [] then k else k + 2) 0 scan.values in
      let passing = (n lsr asked) + 1 in
      ((n * if asked = 0 then 1 else 2) + (if reading || not way.exact then passing * fetched else 0), passing)
  in
  let each = List.map of_scan way.through in
  List.fold_left (fun n (steps, found) -> n + steps + if sorting && not way.sorted then found * sorted else 0) 0 each

let least f = function
  | [] -> None
  | [ way ] -> Some way
  | first :: more -> Some (fst (List.fold_left (fun (a, m) b -> let n = f b in if n < m then (b, n) else (a, m)) (first, f first) more))

(* ---- choosing --------------------------------------------------------------------------------------------------- *)

let everything = { source = Records; runs = [ { prefix = 0; ranges = [ Store.everything ] } ]; values = []; backwards = false; once = false }

(* The ways that some index offers, unsorted ones and sorted ones. Going through all documents is the last. *)
let rec ways (c : Catalog.collection) cost sort nodes =
  let (facts_, _) as said = facts nodes in
  let of_index (i : Catalog.index) =
    if not (i.ready && has_all facts_ i) then None
    else
      let columns = List.map2 (fun field arrays -> { field; arrays }) i.spec.fields i.arrays in
      let given f =
        match (i.spec, f.elements) with
        | { partial = Some (_, filter); _ }, [] -> implied (fst (facts (conjuncts (Matcher.node filter)))) (Field (f.name, f.condition))
        | { sparse = true; fields = [ only ]; _ }, [] -> f.condition = Exists && f.name = only.name
        | _ -> false
      in
      let partly = i.spec.sparse || i.spec.partial <> None in
      Some (candidate said ~source:(Entries i) ~cut:i.cut ~unique:i.spec.unique ~partly ~given columns, i.cut || c.long_ids)
  in
  let of_records = candidate said ~source:Records ~cut:c.long_ids ~unique:true [ id_column ] in
  let all = if of_records.certain then [] else List.filter_map of_index c.indexes in
  let plain = List.filter_map (fun ((c : candidate), _) -> if c.narrow then Some (way c (joined c) ~sorted:(sort = [])) else None) all in
  let in_order = if sort = [] then [] else List.filter_map (fun (c, cut) -> ordered ~cut sort c) ((of_records, c.long_ids) :: all) in
  let either = List.filter_map (function Matcher.Or l as node when not of_records.certain -> branches c cost sort l (List.filter (( != ) node) nodes) | _ -> None) nodes in
  ( plain @ List.map fst either @ [ way of_records (joined of_records) ~sorted:(sort = []) ],
    in_order @ List.filter_map snd either )

(* an [$or] of which every branch has an index; what stands beside it holds for each of them *)
and branches c cost sort l others =
  let beside = List.filter (function Matcher.Or _ -> false | _ -> true) others in
  let alone = List.compare_lengths beside others = 0 in
  let through (ways : way list) ~sorted ~merged =
    { through = List.concat_map (fun w -> List.map (fun s -> { s with once = true }) w.through) ways; sorted; merged;
      exact = alone && List.for_all (fun (w : way) -> w.exact) ways; narrow = true; sure = List.for_all (fun w -> w.sure) ways; order = [] }
  in
  let each = List.map (fun branch -> ways c cost sort (conjuncts branch @ beside)) l in
  let narrow = List.filter (fun w -> w.narrow) in
  let plain = List.map (fun (plain, _) -> least (cost ~sorting:false) (narrow plain)) each in
  if l = [] || List.exists Option.is_none plain then None
  else
    let alike a b = a.order = b.order && not (List.mem "" a.order) && (List.hd a.through).backwards = (List.hd b.through).backwards in
    let in_order = List.map (fun (_, sorted) -> least (cost ~sorting:false) (narrow sorted)) each in
    let merged =
      match in_order with
      | Some first :: more when List.for_all (function Some w -> alike first w | None -> false) more -> Some (through (List.map Option.get in_order) ~sorted:true ~merged:true)
      | _ -> None
    in
    Some (through (List.map Option.get plain) ~sorted:(sort = []) ~merged:false, merged)

(* the bytes of a point that was not cut are the key itself *)
let whole_id = Index.longest_id - Index.hash
let is_id (r : Store.range) = String.length r.lo < whole_id && r.hi <> None && r.hi = Index.successor r.lo && r.lo <> ""
let one_id = function { source = Records; runs = [ { ranges = [ r ]; _ } ]; _ } when is_id r -> Some r.lo | _ -> None
let single r = if is_id r then { r with hi = Some (r.lo ^ "\000") } else r

(* the most frequent query of all, which needs no thought *)
let by_id v =
  let key = Key_codec.encode v in
  if String.length key >= whole_id then None
  else
    let scan = { everything with runs = [ { prefix = 0; ranges = [ { lo = key; hi = Index.successor key } ] } ] } in
    Some { scans = [ scan ]; merged = false; sorted = true; exact = true; whole = false; instead = None }

(* Few documents are found through any index: that is what is expected of one, and no loss. *)
let few = 1000

let choose c selector order ~reading ~limit sizes =
  let nodes = conjuncts (Matcher.node selector) and sort = Sorter.fields order in
  let plan ?instead (w : way) =
    { scans = w.through; merged = w.merged; sorted = w.sorted; exact = w.exact; whole = nodes <> [] && not w.narrow; instead }
  in
  let cost ~sorting = cost sizes ~reading ~sorting in
  let search () =
    let plain, in_order = ways c cost sort nodes in
    let narrow = List.filter (fun w -> w.narrow) plain in
    let plain = if narrow <> [] && sizes.documents < few then narrow else plain in
    match (List.find_opt (fun (w : way) -> w.exact) in_order, List.find_opt (fun w -> w.sure) plain) with
    | Some w, _ when limit <> None -> plan w
    | _, Some w -> plan w
    | _ ->
      let total = cost ~sorting:true in
      let best = Option.get (least total plain) in
      match least total in_order with
      | None -> plan best
      | Some w ->
        let most = total best in
        if total w <= most then plan w
        else (
          match limit with
          | Some n when n * fetched < most -> plan w ~instead:(most / fetched, plan best)
          | _ -> plan best)
  in
  match nodes with
  | _ when Sorter.backwards order ->
    { scans = [ { everything with backwards = true } ]; merged = false; sorted = true; exact = nodes = []; whole = nodes <> []; instead = None }
  | [ Field ("_id", Eq ((Object_id _ | String _ | Int _) as v)) ] -> ( match by_id v with Some plan -> plan | None -> search ())
  | [] when sort = [] -> { scans = [ everything ]; merged = false; sorted = true; exact = true; whole = false; instead = None }
  | _ -> search ()

let explain t : Bson.t =
  let stage scan : Bson.t =
    let direction : Bson.t = String (if scan.backwards then "backward" else "forward") in
    match scan.source with
    | Records when scan.runs = everything.runs -> Document [ ("stage", String "COLLSCAN"); ("direction", direction) ]
    | Records -> Document [ ("stage", String "IDHACK") ]
    | Entries i ->
      Document
        [ ("stage", String "IXSCAN"); ("keyPattern", i.spec.keys); ("indexName", String i.spec.name);
          ("isMultiKey", Bool (List.exists (( <> ) 0) i.arrays)); ("direction", direction) ]
  in
  match t.scans with [ s ] -> stage s | l -> Document [ ("stage", String (if t.merged then "SORT_MERGE" else "OR")); ("inputStages", Array (List.map stage l)) ]
