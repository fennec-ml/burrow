type range = { lo : string; hi : string option }
type run = { prefix : int; ranges : (range * bool) list }
type place = { frame : Cell.frame; areas : Area.t list }
type value = { turned : bool; within : range list; place : place option }
type 'i source = Records | Entries of 'i
type sort_key = { places : (int * bool) list; is_whole : bool; leads : int; before : int; steady : bool }

type 'i scan = {
  source : 'i source;
  runs : run list;
  points : bool;
  values : value list;
  backwards : bool;
  turns : int;
  once : bool;
  certain : bool;
  sort_key : sort_key;
}

type 'i nearest = { index : 'i; begins : range list; beside : value list; frame : Cell.frame; points : bool; certain : bool }

type 'i t = {
  scans : 'i scan list;
  nearest : 'i nearest option;
  text : 'i searched option;
  merged : bool;
  sorted : bool;
  loose : bool;
  each : int;
  nulls : int;
  exact : bool;
  whole : bool;
  instead : (int * 'i t Lazy.t) option;
}

and 'i searched = { words : 'i Text_way.t; others : (Matcher.t * 'i t) option }

type about = { spec : Key.spec; arrays : int list; cut : bool }
type costs = { lying : int; tested : int; fetched : int; asked : int; placed : int; compared : int; sorted : int }
type reads = { read : int; fit : int }

(* what a query is sorted by, and how many of the first ones it wants *)
type order = { by : (string * int) list; collation : Collation.t option; wanted : int }

let unsorted = { by = []; collation = None; wanted = max_int }

type column = { field : Key.field; arrays : int }

(* [leads]: the runs begin with its points *)
type known = Anything | One of string | Points of { leads : bool } | Within

type 'i candidate = {
  scan : 'i scan;
  entries : int Once.t;  (** about how many it has, looked up once for all ways that are made of it *)
  columns : (column * known) list;
  id : (column * known) list;  (** and the [_id] behind them, if anything is said of it, and none has lost its end *)
  ends : int list list;  (** for each run, where its first value ends, its first two, and so on *)
  in_order : Collation.t option -> column -> bool;
      (** whether the entries that are found have all that the documents have there, in the order of this collation; a sparse index leaves some
          of it out *)
  narrow : bool;  (** it does not go through all there is *)
  certain : bool;  (** hardly more than one document for each run *)
  exact : bool;  (** the ranges say all that the selector does *)
}

(* one way to the documents *)
type 'i way = {
  through : 'i scan list;
  entries : int Once.t list;  (** of each of them *)
  merged : bool;
  sorted : bool;
  loose : bool;
  exact : bool;
  narrow : bool;
  sure : bool;  (** hardly more than one document *)
  order : string list;  (** see {!follow} *)
  width : int;  (** how many fields the index has *)
}

type 'i collection = {
  collation : Collation.t option;
  indexes : 'i list;
  insisted : bool;
  about : 'i -> about;
  on_path : 'i -> Key.view -> 'i option;
  by_id : bool;
  long_ids : bool;
  ties_by_id : bool;
  as_inserted : bool;
  by_entries : 'i by_entries option;
  documents : int;
  estimate : 'i scan -> int;
  tried : 'i scan -> entries:int -> steps:int -> reads;
  costs : costs;
}

(* How entries are sorted, by whoever can do that. It is apart from the rest because a page of the web cannot, and has not to load it. *)
and 'i by_entries = {
  key : 'i collection -> order -> 'i candidate -> sort_key * bool;  (** and whether the entries have to be read backwards for that *)
  alike : 'i scan -> int Once.t -> int * int;
  cost :
    alike:('i scan -> int Once.t -> int * int) -> 'i collection -> order -> 'i way -> fit:('i scan -> int Once.t -> int) -> entries:int -> documents:int ->
    found:int -> matching:int -> before:int -> int * int;
}

let successor = Key_codec.successor
let everything = { lo = ""; hi = None }
let is_everything scan = match scan.runs with [ { ranges = [ ({ lo = ""; hi = None }, _) ]; _ } ] -> true | _ -> false
let no_key = { places = []; is_whole = false; leads = 0; before = 0; steady = false }
let have_key scans = scans <> [] && List.for_all (fun scan -> scan.sort_key.is_whole) scans
let have_beginning scans = scans <> [] && List.for_all (fun scan -> scan.sort_key.places <> []) scans
let sorts_entries (plan : _ t) = have_key plan.scans
let point e = { lo = e; hi = successor e }
let range r = { lo = Bounds.lo r; hi = Bounds.hi r }
let run ?(prefix = 0) ranges = { prefix; ranges = List.map (fun range -> (range, false)) ranges }

let scan source runs = { source; runs; points = false; values = []; backwards = false; turns = 0; once = false; certain = false; sort_key = no_key }

let alone ~exact ~whole scan =
  { scans = [ scan ]; nearest = None; text = None; merged = false; sorted = true; loose = false; each = 0; nulls = 0; exact; whole; instead = None }

let of_scan scan = alone ~exact:false ~whole:false scan

let all_ranges run = List.map fst run.ranges

let rec map f plan =
  let scan s = { s with source = (match s.source with Records -> Records | Entries i -> Entries (f i)) } in
  let searched { words; others } = { words = { words with index = f words.index }; others = Option.map (fun (selector, plan) -> (selector, map f plan)) others } in
  { plan with scans = List.map scan plan.scans; nearest = Option.map (fun (n : _ nearest) -> { n with index = f n.index }) plan.nearest;
    text = Option.map searched plan.text; instead = Option.map (fun (most, other) -> (most, lazy (map f (Lazy.force other)))) plan.instead }

let rec within ranges plan =
  let scan s =
    let ranges = ranges s in
    let both (r, inside) { lo; hi } =
      let lo = max r.lo lo and hi = match (r.hi, hi) with Some a, Some b -> Some (min a b) | None, one | one, None -> one in
      match hi with Some hi when String.compare hi lo <= 0 -> None | _ -> Some ({ lo; hi }, inside)
    in
    { s with runs = List.map (fun r -> { r with ranges = List.concat_map (fun one -> List.filter_map (both one) ranges) r.ranges }) s.runs }
  in
  { plan with scans = List.map scan plan.scans; instead = Option.map (fun (most, other) -> (most, lazy (within ranges (Lazy.force other)))) plan.instead }

let asks v = v.within <> [] || v.place <> None
let if_asked values = if List.exists asks values then values else []

(* The place is the value where the runs end, of which nothing else is asked. *)
let asked_inside run values =
  let rec without = function { within = []; place = Some _; _ } as v :: rest -> { v with place = None } :: rest | v :: rest -> v :: without rest | [] -> [] in
  if List.exists snd run.ranges then if_asked (without values) else []

let whole_group start plan =
  let plan = within (fun _ -> [ point start ]) plan in
  { plan with scans = List.map (fun scan -> { scan with values = if_asked scan.values }) plan.scans; each = 0; nulls = 0; instead = None }

(* ---- the fields of an index --------------------------------------------------------------------------- *)

(* the arrays that Path.arrays tells of at the first [n] names, and those behind them *)
let at_first n arrays = if n > Path.bits then arrays else arrays land ((1 lsl n) - 1)
let behind n arrays = arrays land lnot ((1 lsl min n Path.bits) - 1)

(* Whether one entry of the index has to meet both: there is no array on the way to both fields, or they are asked of the same
   element. *)
let together ((x : Facts.t), a) ((y : Facts.t), b) =
  let rec common n (p : Path.t) (q : Path.t) =
    if not (String.equal p.name q.name) then n else match (p.rest, q.rest) with Some p, Some q -> common (n + 1) p q | _ -> n + 1
  in
  let shared = if a.arrays land b.arrays = 0 then 0 else at_first (common 0 a.field.path b.field.path) a.arrays in
  behind (List.fold_left (fun n ((names, _) as e) -> if List.mem e y.elements then max n names else n) 0 x.elements) shared = 0

(* A number in a path can lead to an element that is an array, which is one value in an index and several in a selector. And
   where only some elements have the field, the others have no entry, neither then nor in a sparse index. *)
let doubtful ~sparse column ranges =
  let numbered = Path.has_number column.field.path in
  column.arrays <> 0 && ((numbered && column.arrays land Path.last column.field.path <> 0) || ((numbered || sparse) && Bounds.includes ranges Null))

(* What is asked of the places in a column, if anything is. *)
let located (spec : Key.spec) facts column =
  let asked (f : Facts.t) =
    if String.equal f.name column.field.name then Option.map (fun (area, exact) -> (f, area, exact)) (Covered.asked spec.frame f.condition) else None
  in
  match List.filter_map asked facts with
  | [] -> None
  | first :: more ->
    let one = column.arrays = 0 in
    let all = if one then first :: more else [ first ] in
    let covered = Covered.make spec.frame (List.map (fun (_, area, _) -> area) all) ~points:one in
    (* on a plane, an index takes for a place what is none for a selector *)
    Some (covered, List.map (fun (f, _, exact) -> (f, exact && (one || not spec.frame.on_plane))) all)

(* What is asked of a column, and by which facts: all of them, unless it is arrays that they go into. Then several entries can
   meet them, and only one of them may narrow the search. [taken] is for the columns before, and [fits] says which values the index has. *)
let constrain ?collation ?(fits = Fun.const true) ~sparse taken facts column =
  let possible (f : Facts.t) =
    if not (String.equal f.name column.field.name) then None
    else
      let inside = List.fold_left (fun n (names, _) -> max n names) 0 f.elements in
      match Bounds.of_condition ?collation ~arrays:(behind inside column.arrays <> 0) f.condition with
      | Some (ranges, exact) when fits ranges && (not (doubtful ~sparse column ranges)) && List.for_all (together (f, column)) taken -> Some (f, ranges, exact)
      | _ -> None
  in
  let size (_, ranges, _) = List.fold_left (fun n -> function Bounds.Point _ -> n + 1 | Between _ -> n + 1000) 0 ranges in
  let add (ranges, all) (f, more, exact) =
    if List.for_all (fun (g, _) -> together (f, column) (g, column)) all then (Bounds.intersect ranges more, (f, exact) :: all) else (ranges, all)
  in
  match List.stable_sort (fun a b -> Int.compare (size a) (size b)) (List.filter_map possible facts) with
  | [] -> None
  | (f, ranges, exact) :: more -> Some (List.fold_left add (ranges, [ (f, exact) ]) more)

(* ---- one path of an index on [$**] ------------------------------------------------------------------------

   Such an index is one for each path of which something is asked. An object is in it by what is in it, and an array by its elements, so of a value that
   is one of them nobody finds more than that it is there. Only an empty one is there itself. *)

let in_parts =
  Bounds.union (List.map (fun v -> Bounds.of_rank (Bson.type_rank v)) [ Document []; Array [] ])

let empty_ones = List.map Key_codec.encode [ Document []; Array [] ]

let are_whole ranges =
  let is_whole = function Bounds.Point e when List.mem e empty_ones -> true | r -> Bounds.intersect [ r ] in_parts = [] in
  List.for_all is_whole ranges

let has_objects = List.mem (Bounds.Point (Key_codec.encode (Document [])))

(* Where its paths begin with [a.] the next one is [a/]. *)
let at_paths ({ view; at; _ } : Key.part) =
  let path name = Key_codec.encode (String name) in
  let below name = let begun = Key_codec.beginning (name ^ ".") in Bounds.Between (begun, successor begun) in
  match view with
  | Values _ -> Some (List.map (fun name -> Bounds.Point (path name)) at)
  | Below _ -> Some (Bounds.union (List.concat_map (fun name -> [ Bounds.Point (path name); below name ]) at))
  | Beginning -> None

(* What an index can say of a document that has nothing there is nothing. So it helps only if something has to be there. *)
let parts_of t facts i =
  let { spec; _ } = t.about i in
  let on_paths ({ before; _ } : Key.wildcard) =
    let is_there name = Facts.implied facts (Field (name, Exists)) in
    let of_path name =
      let any test = List.exists (fun (f : Facts.t) -> String.equal f.name name && test f.condition) facts in
      let has_values c = match Bounds.of_condition ?collation:spec.collation ~arrays:false c with Some (ranges, _) -> are_whole ranges | None -> false in
      if any has_values && is_there name then t.on_path i (Values name)
      else if any (function Exists | Type _ -> true | _ -> false) then t.on_path i (Below name)
      else if any (function Not [ Eq Null ] -> true | _ -> false) then
        Option.bind (t.on_path i (Below name)) (fun part -> if List.for_all (Int.equal 0) (t.about part).arrays then Some part else None)
      else None
    in
    let is_known = match spec.partial with None -> true | Some (_, filter) -> Facts.implied ?collation:spec.collation facts (Matcher.node filter) in
    if spec.hidden || (not is_known) || (before > 0 && not (is_there (List.hd spec.fields).name)) then []
    else
      let names = List.sort_uniq String.compare (List.map (fun (f : Facts.t) -> f.name) facts) in
      List.filter_map of_path names @ if before > 0 then Option.to_list (t.on_path i Beginning) else []
  in
  match spec.wildcard with Some ({ part = None; _ } as wildcard) -> on_paths wildcard | _ -> [ i ]

(* A mongod says it in two ways: it has looked for one path in vain, or there were none or several. *)
let refuse_paths t nodes =
  let refuse why = Refused.refuse 291 "%s" why in
  let of_index i =
    let { spec; _ } = t.about i and asked = List.sort_uniq String.compare (List.concat_map Wildcard.asked nodes) in
    let before = Option.fold ~none:0 ~some:(fun (w : Key.wildcard) -> w.before) spec.wildcard in
    let is_led = List.exists (fun (f : Key.field) -> List.mem f.name asked) (List.filteri (fun n _ -> n < before) spec.fields) in
    List.length (List.filter (fun name -> Option.is_some (t.on_path i (Values name))) asked) + if is_led then 1 else 0
  in
  if List.fold_left (fun n i -> n + of_index i) 0 t.indexes = 1 then refuse "$hint: refusing to build whole-index solution, because it's a wildcard index"
  else refuse "No query solutions"

(* ---- what an index can do for a selector ----------------------------------------------------------------- *)

let most_points = 200

(* more ranges than that are not told apart in all the runs: the entries between them are read, and passed *)
let most_ranges = 10_000

(* and so many of the [_id] in an index *)
let few_ranges = 2

let id_column = { field = List.hd Key.id.fields; arrays = 0 }

(* What is asked of the [_id], once for all indexes: with it their entries end. *)
let of_id t facts = constrain ?collation:t.collation ~sparse:false [] facts id_column

(* So it is one more column behind those of an index, if anything is asked of it or it is in the order, and none has lost its end. *)
let behind_values t found by =
  if t.ties_by_id && (not t.long_ids) && (Option.is_some found || List.exists (fun (name, _) -> String.equal name "_id") by) then [ (id_column, found) ] else []

(* [given]: what is said of every document in the index already. [id]: the column behind the values, or that of the records. *)
let candidate t (facts, all) source { spec; arrays; cut } ~partly ~given ~id =
  let columns = List.map2 (fun field arrays -> { field; arrays }) spec.fields arrays and part = Key.part spec in
  let places = List.filter_map (fun c -> if c.field.is_place then Option.map (fun l -> (c, l)) (located spec facts c) else None) columns in
  let place column = List.assq_opt column places in
  let rec bounds taken = function
    | [] -> []
    | ({ field = { name; _ }; _ } as column) :: rest when name == Key.path_name -> of_path taken column rest (Option.get part)
    | column :: rest -> (
      let found =
        match place column with
        | Some (covered, by) -> Some (Covered.all covered, by)
        | None when column.field.is_place || (spec.kind = Plane && column.arrays <> 0) -> None (* there, an array is one value *)
        | None -> constrain ?collation:spec.collation ~sparse:spec.sparse taken facts column
      in
      match found with
      | None -> (column, None) :: bounds taken rest
      (* an index on the earth has an entry for each two values *)
      | Some (_, by) -> (column, found) :: bounds (if spec.kind = Sphere then [] else List.map (fun (f, _) -> (f, column)) by @ taken) rest)
  and of_path taken column rest part =
    let path = (column, Option.map (fun ranges -> (ranges, [])) (at_paths part)) in
    match (part.view, rest) with
    | Values _, value :: rest ->
      let found = constrain ?collation:spec.collation ~fits:are_whole ~sparse:true taken facts value in
      path :: (value, found) :: bounds (List.map (fun (f, _) -> (f, value)) (Option.fold ~none:[] ~some:snd found) @ taken) rest
    | Below _, value :: rest -> path :: (value, None) :: bounds taken rest
    (* what comes behind is not where these columns are *)
    | _ -> path :: List.map (fun column -> (column, None)) rest
  in
  let is_id c = String.equal c.field.name id_column.field.name in
  let of_fields, id =
    match (source, part, id) with
    | Records, _, _ -> (id, [])
    | _, Some { view = Beginning; _ }, _ | _, _, [] -> (bounds [] columns, [])
    | _ -> (bounds [] columns, if List.exists is_id columns then [] else id)
  in
  let bounds = match id with [] -> of_fields | _ -> of_fields @ id in
  let oriented (column, _) ranges = if column.field.down then Bounds.turned ranges else ranges in
  (* what is noted of paths lies before all entries, see Key.note *)
  let behind_notes range = if range.lo = "" && Option.is_some part then { range with lo = Key.first_key } else range in
  let after prefix e = if prefix = "" then e else prefix ^ e in
  let behind prefix r =
    behind_notes { lo = after prefix (Bounds.lo r); hi = (match Bounds.hi r with Some hi -> Some (after prefix hi) | None -> successor prefix) }
  in
  let run_in (c : Covered.t) prefix = { prefix = String.length prefix; ranges = List.map (fun (r, inside) -> (behind prefix r, inside)) c.ranges } in
  let run ranges prefix = run ~prefix:(String.length prefix) (List.map (behind prefix) ranges) in
  let are_several ranges = List.compare_length_with ranges 1 > 0 in
  let is_behind column = match id with [ (id, _) ] -> column == id | _ -> false in
  (* where the runs begin, with the ends of the values that are there, and how many columns say it *)
  let rec lead prefixes n = function
    | ((column, Some (ranges, _)) as bound) :: rest
      when Bounds.points ranges && (n = 0 || List.length ranges * List.length prefixes <= most_points) && not (is_behind column && are_several ranges) ->
      let values = List.map Bounds.lo (oriented bound ranges) in
      let more (prefix, ends) v = let p = after prefix v in (p, String.length p :: ends) in
      lead (List.concat_map (fun prefix -> List.map (more prefix) values) prefixes) (n + 1) rest
    | rest -> (prefixes, n, rest)
  in
  let begins, leading, rest = lead [ ("", []) ] 0 bounds in
  let prefixes = List.map fst begins in
  let led, covered, run =
    match rest with
    (* From the first one to the last one. An entry between them is asked, for of one [_id] there is no more than that. *)
    | (column, Some ((first :: _ as ranges), _)) :: _ when is_behind column && List.compare_length_with ranges few_ranges > 0 ->
      (leading, None, run [ Bounds.Between (Bounds.lo first, Bounds.hi (List.nth ranges (List.length ranges - 1))) ])
    | ((column, Some (ranges, _)) as bound) :: _ when List.length ranges * List.length prefixes <= most_ranges -> (
      match place column with
      | Some (covered, _) -> (leading + 1, Some covered, run_in covered)
      | None -> (leading + 1, None, run (oriented bound ranges)))
    | _ -> (leading, None, fun p -> { prefix = String.length p; ranges = [ (behind_notes (point p), false) ] })
  in
  let value i ((column, found) as bound) =
    let ranges = match found with Some (ranges, _) when i >= led -> oriented bound ranges | _ -> [] in
    { turned = column.field.down; within = List.map range ranges; place = Option.map (fun (c, _) -> { frame = spec.frame; areas = c.Covered.areas }) (place column) }
  in
  let nothing = List.exists (function _, Some ([], _) -> true | _ -> false) bounds in
  let values = if places <> [] || List.exists Option.is_some (List.filteri (fun i _ -> i >= led) (List.map snd bounds)) then List.mapi value bounds else [] in
  let known i (column, found) =
    ( column,
      match found with
      | None -> Anything
      | Some ([ Bounds.Point e ], _) -> One e
      | Some (ranges, _) when Bounds.points ranges -> Points { leads = i < leading }
      | Some _ -> Within )
  in
  let columns = List.mapi known of_fields in
  let id = List.map (known (List.length columns)) id in
  let taken = List.concat_map (function column, Some (_, by) -> List.map (fun (f, exact) -> (f, exact, column)) by | _, None -> []) bounds in
  let anywhere (f : Facts.t) column = List.for_all (fun (g, _, other) -> together (f, column) (g, other)) taken in
  let exact = all && (not cut) && List.for_all (fun f -> List.exists (fun (g, exact, _) -> f == g && exact) taken || given f) facts in
  (* of the entries of a document one has the value that is asked for; those that have lost their end may have it too *)
  let once = List.exists (fun (c, known) -> c.arrays <> 0 && (cut || match known with One _ -> false | _ -> true)) columns in
  let exact, once =
    match (part, spec.wildcard) with
    | Some { view = Values name; at = [ _ ]; _ }, Some { paths; before; _ } ->
      (* an object of which the index leaves out all that is in it is there as an empty one *)
      let is_empty = function _, Some (ranges, _) -> has_objects ranges | _, None -> false in
      (* behind a long value the path is lost as well, and then all that a document has there look alike *)
      (exact && (Wildcard.has_all_below paths name || not (List.exists is_empty bounds)), once || (cut && before > 0))
    | Some { view = Below _; at = [ _ ]; _ }, _ | Some { view = Beginning; _ }, _ -> (exact, true)
    | Some _, _ -> (false, true)
    | None, _ -> (exact, once)
  in
  (* of its own fields, for which it can be unique *)
  let points = leading >= List.length columns in
  let runs = if nothing then [] else List.map run prefixes in
  let scan = { source; runs; points; values; backwards = false; turns = 0; once; certain = exact; sort_key = no_key } in
  let entries = Once.make (fun () -> t.estimate scan) in
  (* where there are many places, smaller cells pay *)
  let refined covered =
    let each = Once.get entries / List.length prefixes in
    let finer = Covered.finer spec.frame covered ~points:(List.for_all (fun (c, _) -> c.arrays = 0) places) ~entries:each in
    { scan with runs = (if finer == covered then scan.runs else List.map (run_in finer) prefixes) }
  in
  { scan = (match covered with Some covered when not nothing -> refined covered | _ -> scan);
    entries;
    columns;
    id;
    ends = (if nothing then [] else List.map (fun (_, ends) -> List.rev ends) begins);
    in_order =
      (fun collation c ->
        (not c.field.is_place)
        && (Collation.same (if c == id_column then t.collation else spec.collation) collation || match List.assq_opt c bounds with Some (Some (ranges, _)) -> not (Bounds.has_text ranges) | _ -> false)
        && (c.arrays = 0 || ((not spec.sparse) && List.assq c columns = Anything && anywhere { name = ""; condition = Exists; elements = [] } c)));
    narrow = partly || snd (List.hd bounds) <> None;
    certain = Key.is_unique spec && points;
    exact }

(* the documents as they lie, if nothing is said of the [_id]; [exact]: if nothing is said at all *)
let all_records t ~exact =
  { scan = { (scan Records [ run [ everything ] ]) with certain = exact };
    entries = Once.make (fun () -> t.documents);
    columns = [ (id_column, Anything) ];
    id = [];
    ends = [ [] ];
    in_order = (fun collation _ -> Collation.same t.collation collation);
    narrow = false;
    certain = false;
    exact }

(* ---- the same index for all branches --------------------------------------------------------------------------

   Where each branch of an [$or] can go through the same index, one scan finds all that any of them wants, each entry once and in the order of the
   index. So the next page of a list, [a < x], or [a = x and b < y], is what lies between two keys. *)

let is_same t a b =
  let part i = Key.part (t.about i).spec in
  match (a, b) with
  | Records, Records -> true
  | Entries a, Entries b -> a == b || (match (part a, part b) with Some a, Some b -> a.whole == b.whole && a.view = b.view && a.at = b.at | _ -> false)
  | _ -> false

(* What they ask of the later values has to be the same, for that is asked of every entry. *)
let in_one t candidates =
  let same a b = Option.is_none a.place && Option.is_none b.place && a.within = b.within in
  let asks_the_same a b = List.compare_lengths a b = 0 && List.for_all2 same a b in
  match List.filter (fun c -> c.scan.runs <> []) candidates with
  | first :: _ as all when List.for_all (fun (c : _ candidate) -> c.narrow && asks_the_same c.scan.values first.scan.values) all ->
    let of_all test = List.for_all test all in
    let said = List.map (fun c -> Array.of_list (List.map snd (c.columns @ c.id))) all in
    let all_say i test = List.for_all (fun known -> test (if i < Array.length known then known.(i) else Anything)) said in
    (* so many of the fields have single values in each of them, with which the runs begin *)
    let leading = List.fold_left (fun n c -> Int.min n (List.length (List.hd c.ends))) (List.length first.columns) all in
    let known i (column, known) =
      ( column,
        match known with
        | One _ when all_say i (( = ) known) -> known
        | _ when i < leading -> Points { leads = true }
        | _ -> if all_say i (( <> ) Anything) then Within else Anything )
    in
    let of_run (run : run) ends =
      let ends = List.filteri (fun i _ -> i < leading) ends and ranges = all_ranges run in
      (String.sub (List.hd ranges).lo 0 (List.fold_left (fun _ last -> last) 0 ends), ends, ranges)
    in
    let add runs ((begins, ends, ranges) as run) =
      match runs with (before, _, more) :: others when String.equal before begins -> (before, ends, List.rev_append ranges more) :: others | _ -> run :: runs
    in
    let runs = List.concat_map (fun c -> List.map2 of_run c.scan.runs c.ends) all in
    let runs = List.fold_left add [] (List.sort (fun (a, _, _) (b, _, _) -> String.compare b a) runs) in
    let union ranges = List.map range (Bounds.union (List.map (fun { lo; hi } -> Bounds.Between (lo, hi)) ranges)) in
    let columns = List.mapi known first.columns in
    let several (c, known) = c.arrays <> 0 && match known with One _ -> false | _ -> true in
    let scan =
      { first.scan with
        runs = List.map (fun (begins, _, ranges) -> run ~prefix:(String.length begins) (union ranges)) runs;
        points = of_all (fun c -> c.scan.points);
        once = List.exists several columns || not (of_all (fun c -> not c.scan.once));
        certain = of_all (fun c -> c.scan.certain) }
    in
    let in_order_of collation column (c : _ candidate) =
      List.exists (fun (d, _) -> String.equal d.field.name column.field.name && c.in_order collation d) (c.columns @ c.id)
    in
    Some
      { scan; entries = Once.make (fun () -> t.estimate scan); columns;
        id = (match List.find_opt (fun c -> c.id <> []) all with Some { id; _ } -> List.map (known (List.length columns)) id | None -> []);
        ends = List.map (fun (_, ends, _) -> ends) runs;
        in_order = (fun collation column -> of_all (in_order_of collation column));
        narrow = true; certain = of_all (fun (c : _ candidate) -> c.certain); exact = of_all (fun (c : _ candidate) -> c.exact) }
  | _ -> None

(* ---- the order ----------------------------------------------------------------------------------------------

   The entries of an index come in the order of its fields, and on disk then of the ids. A field of which one value is known
   takes no part. If the search has several points for the leading fields, the entries behind each are in the order of the
   fields that follow, and merging them keeps it. With arrays the first entry of a document counts: it is the one that a sort
   goes by. Whoever can turn in each group of entries with the same first values follows an order as well that goes down by these
   and then up. *)

(* [back]: it goes backwards. [groups]: so many first fields make a group in which it goes the other way, or 0 if it does not turn. [loose]: more fields come
   behind the order. [parts]: what it is made of, the fields in the keys, with an empty name for one between them that does not count, and those that have one
   value. Where that is the same without a gap the keys of two indexes can be compared. [before]: so many fields come before the first that is followed. *)
type following = { back : bool; groups : int; loose : bool; parts : string list; before : int }

(* where the other direction begins *)
let turning = "\000"

(* each of those that are merged needs room for a group *)
let may_turn t c ~merged = Option.is_some t.by_entries && ((not merged) || List.compare_length_with c.scan.runs most_points <= 0)

(* With [compared] a field that has one value is followed like any other. *)
let follow t (sort : order) c columns ~in_order ~merged ~compared =
  let is_one name = function { field; arrays = 0 }, One e when field.name = name -> Some (name ^ "\000" ^ e) | _ -> None in
  let constant name = if compared then None else List.find_map (is_one name) columns in
  let passed = function _, One _ -> true | _, Points { leads } -> merged && leads | _ -> false in
  (* [towards]: forwards (1) or backwards (-1), or not known yet (0) *)
  let rec go n towards groups parts before sort columns =
    match sort with
    | [] ->
      let loose = List.exists (function _, One _ -> false | _ -> true) columns in
      Some { back = towards < 0 <> (groups > 0); groups; loose; parts = List.rev parts; before }
    | (name, dir) :: later -> (
      match (constant name, columns) with
      | Some part, _ -> go n towards groups (part :: parts) before later columns
      | None, [] -> None
      | None, ((col, _) as column) :: rest ->
        let way = if col.field.down <> (dir < 0) then -1 else 1 in
        let goes_on = towards = 0 || towards = way in
        if name = col.field.name && in_order col && (compared || not (passed column)) && (goes_on || (groups = 0 && may_turn t c ~merged)) then
          if goes_on then go (n + 1) way groups (name :: parts) before later rest else go (n + 1) way n (name :: turning :: parts) before later rest
        else if not (passed column) then None
        else if towards = 0 then go (n + 1) towards groups parts (before + 1) sort rest
        else go (n + 1) towards groups ("" :: parts) before sort rest)
  in
  go 0 0 0 [] 0 sort.by columns

(* ---- the ways to the documents -------------------------------------------------------------------------------- *)

(* the bytes of the values that are known at the beginning of all keys *)
let rec known_first = function (_, One e) :: rest -> String.length e + known_first rest | _ -> 0

(* runs that need not be merged are one *)
let joined c = { c.scan with runs = [ { prefix = known_first (c.columns @ c.id); ranges = List.concat_map (fun r -> r.ranges) c.scan.runs } ] }
let turned scan = { scan with backwards = true; runs = List.rev_map (fun r -> { r with ranges = List.rev r.ranges }) scan.runs }

let along (c : _ candidate) scan ~sorted =
  { through = [ scan ]; entries = [ c.entries ]; merged = false; sorted; loose = false; exact = c.exact; narrow = c.narrow; sure = c.certain; order = [];
    width = List.length c.columns }

let way t sort c =
  let one_place = match c.scan.source with Records -> not c.narrow | Entries _ -> List.for_all (function _, One _ -> true | _ -> false) c.columns in
  let one = c.certain && List.compare_length_with c.scan.runs 1 <= 0 in
  let sort_key, backwards = match t.by_entries with Some { key; _ } -> key t sort c | None -> (no_key, false) in
  let scan = { (joined c) with sort_key } in
  let scan = if backwards then turned scan else scan in
  (* one document is sorted too, for that can be refused *)
  along c scan ~sorted:(sort.by = [] && ((not t.as_inserted) || one || one_place))

let in_an_order t ~in_or (sort : order) c =
  let columns = c.columns @ c.id and in_order = c.in_order sort.collation in
  let through scan ~merged { back; groups; loose; parts; _ } =
    let scan = if groups = 0 then scan else { scan with turns = groups } in
    { (along c (if back then turned scan else scan) ~sorted:true) with merged; loose; order = parts }
  in
  let follow = follow t sort c columns ~in_order in
  (* The next page of a list is asked for with [a < x], or [a = x and b < y]. Where [a] has one value it takes part, too, so that the
     entries of both can be compared: from the end of the last value that does not count. *)
  let compared { before; _ } =
    let from (run : run) ends = if before = 0 then Some { run with prefix = 0 } else Option.map (fun prefix -> { run with prefix }) (List.nth_opt ends (before - 1)) in
    let runs = List.map2 from c.scan.runs c.ends in
    if List.mem None runs then None else Some { c.scan with runs = List.filter_map Fun.id runs }
  in
  let to_compare found = Option.map (fun scan -> through scan ~merged:true found) (compared found) in
  let usual =
    match follow ~merged:false ~compared:false with
    | Some found -> Some (through (joined c) ~merged:false found)
    | None -> Option.map (through c.scan ~merged:true) (follow ~merged:true ~compared:false)
  in
  let also = if in_or then Option.bind (follow ~merged:true ~compared:true) to_compare else None in
  Option.to_list usual @ Option.to_list also

let ordered t ~cut ~in_or sort c = if cut || sort.by = [] then [] else in_an_order t ~in_or sort c

(* ---- what they cost ----------------------------------------------------------------------------------------------- *)

(* of all of its scans, each with the number of its entries *)
let sum f (way : _ way) = List.fold_left2 (fun n scan entries -> n + f scan entries) 0 way.through way.entries

(* how many of the later values in a key are asked for something *)
let asked scan = List.fold_left (fun n v -> if v.within = [] then n else n + 1) 0 scan.values
let is_asked (way : _ way) = List.exists (fun scan -> asked scan > 0) way.through

(* So many entries lead to as many documents, but to no more than there are. Where only the fields before the paths are looked at, each document is there with
   all of its paths. *)
let documents_of t scan fit =
  match scan.source with
  | Entries i when (match Key.part (t.about i).spec with Some { view = Beginning; _ } -> true | _ -> false) ->
    let all = t.estimate { scan with runs = [ run [ everything ] ] } in
    Int.min fit ((fit * t.documents / Int.max 1 all) + 1)
  | _ -> Int.min fit t.documents

(* what is asked of a later value is thought to leave one entry in four *)
let guessed t scan entries =
  let read = Once.get entries in
  { read; fit = documents_of t scan (Int.min read ((read lsr (2 * asked scan)) + 1)) }

let at_worst t scan entries = let n = Once.get entries in { read = n; fit = documents_of t scan n }

(* a few entries are read as soon as tried *)
let tried t ~steps scan entries =
  let all = Once.get entries in
  if asked scan = 0 || all < 64 then guessed t scan entries
  else let { read; fit } = t.tried scan ~entries:all ~steps in { read; fit = documents_of t scan fit }

let once f ~by =
  let known = ref [] in
  fun it ->
    match List.assq_opt (by it) !known with
    | Some found -> found
    | None -> let found = f it in known := (by it, found) :: !known; found

(* The same ranges can be a part of several ways, and are asked about once. *)
let of_ranges f =
  let f = once (fun (scan, entries) -> f scan entries) ~by:snd in
  fun scan entries -> f (scan, entries)

(* What one document costs. Where an entry says all there is to know, it is asked nothing. *)
let to_look_at t scan =
  (match scan.source with Records -> t.costs.lying | Entries _ -> t.costs.fetched) + if scan.certain then 0 else t.costs.asked

(* What it costs to go a way to its end, before anything is put in order: for the entries, and for the documents that they lead to, at least [known]. *)
let spent t reads ~reading ~known way =
  let to_read scan entries =
    let { read; _ } = reads scan entries in
    read * match scan.source with Records -> to_look_at t scan | Entries _ -> if asked scan = 0 then 1 else t.costs.tested
  in
  let known = match way.through with [ _ ] -> known | _ -> 0 in
  let to_fetch scan entries = match scan.source with Records -> 0 | Entries _ -> Int.max known (reads scan entries).fit * to_look_at t scan in
  (sum to_read way, if reading || not way.exact then sum to_fetch way else 0)

let cost t reads ~reading way = let entries, documents = spent t reads ~reading ~known:0 way in entries + documents

(* Of so many, those that are among the first ones so far when they come: the later one comes the less of a chance it has. *)
let entering ~wanted n =
  let first = float_of_int (Int.max 1 wanted) and all = float_of_int n in
  if wanted < n then int_of_float (first *. (1. +. log (all /. first))) else n

let to_sort (costs : costs) ~wanted n = (n * costs.compared) + (entering ~wanted n * costs.sorted)

let part_of n ~wanted ~all = int_of_float (float_of_int n *. float_of_int wanted /. float_of_int (Int.max 1 all))

(* What each of these costs to its end, and until so many are found as are wanted. All of them lead to the same documents. How many these are an index
   knows if it says all that is asked for. If there is none, they are no more than what fits on any way, and are thought to lie everywhere on it. *)
let costs t (sort : order) reads ~reading ways =
  let least_of n = List.fold_left (fun least w -> Int.min least (n w)) max_int in
  let knows (w : _ way) = w.exact && not (is_asked w || List.exists (fun scan -> scan.once) w.through) in
  let known = match List.filter knows ways with [] -> 0 | sure -> least_of (sum (fun _ -> Once.get)) sure in
  let fit scan entries = (reads scan entries).fit in
  let matching = Int.max known (least_of (sum fit) ways) in
  let in_order = if sort.by <> [] then to_sort t.costs ~wanted:sort.wanted matching else if reading then matching * t.costs.placed else 0 in
  let of_way (w : _ way) =
    let entries, documents = spent t reads ~reading ~known w and found = if w.exact then matching else Int.max matching (sum fit w) in
    (* All the others can come before those that are wanted. How many these are is only about right. *)
    let before = if w.exact then 0 else found - (known * 7 / 8) in
    match t.by_entries with
    | Some { cost; alike; _ } when (not w.sorted) && have_beginning w.through -> cost ~alike t sort w ~fit ~entries ~documents ~found ~matching ~before
    | _ ->
      let all = entries + documents + if w.sorted then 0 else in_order in
      if sort.wanted < matching && w.sorted && (w.narrow || sort.by <> []) then
        (part_of all ~wanted:(Int.min found (before + sort.wanted)) ~all:found, part_of all ~wanted:sort.wanted ~all:matching)
      else (all, all)
  in
  let of_way = once of_way ~by:Fun.id in
  ((fun w -> fst (of_way w)), fun w -> snd (of_way w))

(* The costs are estimates. If they are about the same, it is the index with fewer fields. *)
let least cost = function
  | [] -> None
  | [ way ] -> Some way
  | first :: more ->
    let better (a, n) (b, m) = if a.width < b.width then n <= m + (m / 8) else if a.width = b.width then n < m else n + (n / 8) < m in
    let less a b = let b = (b, cost b) in if better b a then b else a in
    Some (fst (List.fold_left less (first, cost first) more))

(* ---- sorting entries ---------------------------------------------------------------------------------------------- *)

(* So many of these places rise from entry to entry while so many values before them stay the same, and whether they do so in all entries. And whether these have to be
   read backwards for that. What has one value is always in order. *)
let rising columns places =
  let is_one i = i >= 0 && match List.nth_opt columns i with Some (_, One _) -> true | _ -> false in
  let rec varied i = if is_one i then varied (i + 1) else i in
  let column i = if i < 0 then List.length columns else i in
  let rec go n next = function
    | (i, _) :: rest when is_one i -> go (n + 1) next rest
    | (i, turned) :: rest when (column i, turned) = next -> go (n + 1) (varied (column i + 1), turned) rest
    | _ -> n
  in
  match List.find_opt (fun (i, _) -> not (is_one i)) places with
  | Some (i, turned) ->
    (* What was made later has a later id, and often greater values as well: so those with the last ids are looked for among the greatest ones. *)
    let is_down = i < 0 && List.fold_left (fun down (c, known) -> match known with One _ -> down | _ -> c.field.down) false columns in
    if is_down then (0, 0, false, not turned) else (go 0 (column i, turned) places, column i, varied 0 = column i, turned)
  | None -> (0, 0, false, false)

(* The places in an entry of what its document is sorted by, up to the first field that it does not have: an array has several entries, and in an index on
   [$**] each has another field. If two of the others could be arrays every document has to be looked at, for that is refused. And if all documents are wanted that
   match, and each has to be asked, it is these that are sorted: there can be many more entries. *)
let sort_key t (sort : order) c =
  let place (name, dir) =
    let at i down = Some (i, down <> (dir < 0)) in
    match List.find_index (fun (col, _) -> String.equal col.field.name name) c.columns with
    | Some i -> let col, _ = List.nth c.columns i in if col.arrays = 0 && c.in_order sort.collation col then at i col.field.down else None
    | None -> if name = "_id" && t.ties_by_id && Collation.same t.collation sort.collation then at (-1) false else None
  in
  let key places ~is_whole =
    let leads, before, steady, backwards = rising c.columns places in
    ({ places; is_whole; leads; before; steady }, backwards)
  in
  let rec go places = function
    | [] -> if sort.wanted < max_int || c.exact then key (List.rev places) ~is_whole:(places <> []) else (no_key, false)
    | field :: rest as others -> (
      match place field with
      | Some at -> go (at :: places) rest
      | None when sort.wanted < max_int && List.compare_length_with (List.filter (fun (name, _) -> name <> "_id") others) 1 <= 0 ->
        key (List.rev places) ~is_whole:false
      | None -> (no_key, false))
  in
  match c.scan.source with Entries i when (t.about i).spec.kind <> Wildcard -> go [] sort.by | _ -> (no_key, false)

(* To its end, and until there are enough. An entry has what it is sorted by, where a document has to be asked. The groups of those that have the same values before that are
   thought to be like the first one. *)
let cost_by_entries ~alike t (sort : order) (w : _ way) ~fit ~entries ~documents ~found ~matching ~before =
  let is_whole = have_key w.through in
  let sorting n = (n * t.costs.compared / 2) + (entering ~wanted:sort.wanted n * t.costs.sorted) in
  let looking n = part_of documents ~wanted:n ~all:found in
  let all = entries + sorting found + if is_whole && w.exact then looking (Int.min sort.wanted found) else documents in
  if sort.wanted >= matching then (all, all)
  else
    let each test = List.for_all (fun scan -> test scan.sort_key) w.through in
    (* In each group until one comes too late. To come to the next one takes as long as some [more]. *)
    let until needed =
      let read ~more scan entries =
        let all = fit scan entries in
        let group, ties = alike scan entries in
        let groups = if group >= all then 1 else all / Int.max 1 group in
        if all <= needed then all else Int.min all (entering ~wanted:needed (needed * groups) + (groups * (ties + more)))
      in
      let all = sum (read ~more:16) w in
      let entering = entering ~wanted:needed all in
      (* with the beginning of the key alone those that have the same one are all looked at *)
      let looked_at = if is_whole then if w.exact then needed else entering else if each (fun key -> key.leads > 0) then sum (read ~more:0) w else (entering + all) / 2 in
      part_of entries ~wanted:all ~all:found + sorting all + looking looked_at
    in
    let all = if each (fun key -> key.steady) then Int.min all (until (Int.min found (before + sort.wanted))) else all in
    (* as many more have to be looked at as do not match *)
    (all, until (Int.min found (part_of found ~wanted:sort.wanted ~all:matching)))

let by_entries ~alike = { key = sort_key; alike = (fun scan _ -> alike scan); cost = cost_by_entries }

(* ---- choosing --------------------------------------------------------------------------------------------------- *)

let has_all facts (spec : Key.spec) =
  let asked test = List.exists (fun (field : Key.field) -> test field (fun (f : Facts.t) -> String.equal f.name field.name)) spec.fields in
  (not spec.hidden)
  && (match spec.kind with
      | Ordered | Hashed -> (not spec.sparse) || asked (fun field _ -> Facts.implied facts (Field (field.name, Exists)))
      (* without a place a document is not in it *)
      | Sphere | Plane -> asked (fun field at -> field.is_place && List.exists (fun f -> at f && Covered.asked spec.frame f.condition <> None) facts)
      | Wildcard -> Option.is_some (Key.part spec)
      | Text | Columns -> false)
  && match spec.partial with None -> true | Some (_, filter) -> Facts.implied ?collation:spec.collation facts (Matcher.node filter)

(* what is said of each document in it, so that nobody has to ask again *)
let given (spec : Key.spec) =
  let is_there name (f : Facts.t) = f.elements = [] && f.condition = Exists && String.equal f.name name in
  let of_fields =
    match (spec, Key.part spec) with
    | { sparse = true; fields = [ only ]; _ }, _ -> is_there only.name
    | _, Some { view = Values name | Below name; _ } -> is_there name
    | _ -> Fun.const false
  in
  match spec with
  | { partial = Some (_, filter); collation; _ } ->
    let known, _ = Facts.of_nodes (Facts.conjuncts (Matcher.node filter)) in
    fun (f : Facts.t) -> of_fields f || (f.elements = [] && Facts.implied ?collation known (Field (f.name, f.condition)))
  | _ -> of_fields

let is_first_of (sort : order) name = match sort.by with (first, _) :: _ -> String.equal first name | [] -> false

(* Only what is wanted is read, in the order in which it is wanted. *)
let is_certain (w : _ way) = w.exact && w.sorted && not (is_asked w)

(* the ways of a candidate, an unsorted one, and sorted ones *)
let through ~in_or ~gaps t sort ((c : _ candidate), cut) =
  let in_order = ordered t ~cut ~in_or sort c in
  (* its entries can come in this order, or in each of its groups *)
  let may_lead () = t.by_entries <> None && sort.wanted < max_int && List.exists (fun (c, _) -> is_first_of sort c.field.name) c.columns in
  let leads { sort_key; _ } = sort_key.places <> [] && (sort_key.steady || gaps) in
  let way =
    (* what an index has in order need not be sorted, but for a branch *)
    if in_order <> [] && not in_or then None
    else if c.narrow || t.insisted || (gaps && asked c.scan > 0) then Some (way t sort c)
    else if may_lead () then let w = way t sort c in if List.exists leads w.through then Some w else None
    else None
  in
  (way, in_order)

(* to look for a better way for a branch takes longer than to look at so many documents *)
let few_of_a_branch = 16

(* What leads to all documents that meet some conditions, with [None] for what goes through several indexes, and the ways through it, unsorted ones
   and sorted ones. A branch of an [$or] is asked for its ways only if one scan is not enough for all branches. *)
type 'i leading = {
  candidates : ('i candidate * bool) option list;
  ways : ('i way list -> ('i way -> int) * ('i way -> int)) -> 'i way list * 'i way list;
  last : unit -> 'i way list;  (** through the documents as they lie *)
}

(* Going through all documents is the last way, but for an index that somebody insists on, which is gone through then. [in_or]: for a branch, which has
   no use for what does not narrow it, and whose ways have to be like those of the others. [gaps]: also those through indexes that begin with fields of
   which nothing is said. If these have few values, one can jump from one to the next. *)
let rec leading ?(in_or = false) ?(gaps = false) t sort nodes =
  let (facts, _) as said = Facts.of_nodes nodes in
  let found = of_id t facts in
  let id = behind_values t found sort.by in
  let is_there name = List.exists (fun (f : Facts.t) -> String.equal f.name name) facts in
  let is_sorted_by name = List.exists (fun (field, _) -> String.equal field name) sort.by in
  let of_index i =
    let { spec; cut; _ } as about = t.about i in
    let part = Key.part spec in
    let partly = spec.sparse || spec.partial <> None || Option.is_some part || List.exists (fun (f : Key.field) -> f.is_place) spec.fields in
    let first = match spec.fields with f :: _ -> f.name | [] -> "" in
    let in_gaps (f : Key.field) = is_there f.name || (t.by_entries <> None && is_first_of sort f.name) in
    let helps = partly || is_there first || ((not in_or) && (is_sorted_by first || (gaps && List.exists in_gaps spec.fields))) in
    let is_led { columns; _ } =
      match part with
      | Some { view = Values name; _ } -> List.exists (fun (c, known) -> String.equal c.field.name name && known <> Anything) columns
      | _ -> true
    in
    if t.insisted || (helps && has_all facts spec) then
      let c = candidate t said (Entries i) about ~partly ~given:(given spec) ~id in
      if is_led c && (c.narrow || not in_or) then Some (c, cut || t.long_ids) else None
    else None
  in
  let records =
    let about = { spec = Key.id_in t.collation; arrays = [ 0 ]; cut = t.long_ids } in
    match found with
    | Some _ when t.by_id -> Some (candidate t said Records about ~partly:false ~given:(fun _ -> false) ~id:[ (id_column, found) ])
    | _ -> if in_or then None else Some (all_records t ~exact:(nodes = [] && not t.long_ids))
  in
  let is_one = match records with Some c -> c.certain | None -> false in
  let all = if is_one then [] else List.filter_map of_index (List.concat_map (parts_of t facts) t.indexes) in
  let of_node = function
    | Selector.Or l as node when not is_one -> Some (branches ~in_or ~gaps t sort l (List.filter (( != ) node) nodes))
    | _ -> None
  in
  let either = List.filter_map of_node nodes in
  let of_records = match records with Some c when t.by_id -> ordered t ~cut:t.long_ids ~in_or sort c | _ -> [] in
  let last () = match records with Some c when not (t.insisted || ((not in_or) && of_records <> [])) -> [ way t sort c ] | _ -> [] in
  let ways costs =
    let through_all = List.map (through ~in_or ~gaps t sort) all and either = List.map (fun e -> e.ways costs) either in
    (List.filter_map fst through_all @ List.concat_map fst either, of_records @ List.concat_map snd through_all @ List.concat_map snd either)
  in
  let by_id = match records with Some c when t.by_id && c.narrow -> [ (c, t.long_ids) ] | _ -> [] in
  { candidates = (if in_or then List.map Option.some (by_id @ all) @ List.concat_map (fun e -> e.candidates) either else []); ways; last }

(* an [$or] of which every branch has an index; what stands beside it holds for each of them *)
and branches ~in_or ~gaps t sort l others =
  let beside = List.filter (function Selector.Or _ -> false | _ -> true) others in
  let alone = List.compare_lengths beside others = 0 in
  let each = List.map (fun branch -> leading ~in_or:true ~gaps t sort (Facts.conjuncts branch @ beside)) l in
  if each = [] || List.exists (fun b -> b.candidates = []) each then { candidates = []; ways = (fun _ -> ([], [])); last = (fun () -> []) }
  else
    (* one scan for all branches, with what it has of each *)
    let in_all (c : _ candidate) cut =
      let same b = List.find_map (function Some ((d : _ candidate), _) when is_same t c.scan.source d.scan.source -> Some d | _ -> None) b.candidates in
      let those = List.filter_map same each in
      if List.compare_lengths those each < 0 then None
      else
        let of_all c = { c with exact = c.exact && alone; scan = { c.scan with certain = c.scan.certain && alone } } in
        Option.map (fun one -> ((of_all one, cut), those)) (in_one t those)
    in
    let found = List.filter_map (function Some (c, cut) -> in_all c cut | None -> None) (List.hd each).candidates in
    let candidates = List.map fst found and has_one b = List.compare_length_with b.candidates 1 = 0 in
    (* there is no other way for any of them, or none that would be worth it *)
    let is_enough (_, those) = List.for_all2 (fun b (c : _ candidate) -> has_one b || Once.get c.entries <= few_of_a_branch) each those in
    let is_apart = found = [] || not (List.for_all has_one each) in
    let ways costs =
      let through_one = List.map (through ~in_or ~gaps t sort) candidates in
      let plain = List.filter_map fst through_one and in_order = List.concat_map snd through_one in
      if List.exists is_certain (in_order @ plain) || ((sort.by = [] || in_order <> []) && List.exists is_enough found) then (plain, in_order)
      else
        let all ways ~sorted ~order =
          let of_branch (s : _ scan) = { s with once = true; certain = s.certain && alone } in
          { through = List.concat_map (fun w -> List.map of_branch w.through) ways;
            entries = List.concat_map (fun (w : _ way) -> w.entries) ways;
            merged = sorted;
            sorted = sorted || (sort.by = [] && not t.as_inserted);
            loose = true;
            exact = alone && List.for_all (fun (w : _ way) -> w.exact) ways;
            narrow = true;
            sure = List.for_all (fun w -> w.sure) ways;
            order;
            width = List.fold_left (fun widest (w : _ way) -> Int.max widest w.width) 1 ways }
        in
        let least ways =
          match List.filter (fun (w : _ way) -> w.narrow) ways with [] -> None | [ way ] -> Some way | ways -> least (fst (costs ways)) ways
        in
        let each = List.map (fun b -> let plain, in_order = b.ways costs in (plain @ b.last (), in_order)) each in
        let alike a b = a.order = b.order && (not (List.mem "" a.order)) && (List.hd a.through).backwards = (List.hd b.through).backwards in
        let merged_with first =
          let those = List.map (fun (_, in_order) -> least (List.filter (alike first) in_order)) (List.tl each) in
          if (not first.narrow) || first.order = [] || List.exists Option.is_none those then None
          else Some (all (first :: List.filter_map Fun.id those) ~sorted:true ~order:first.order)
        in
        let merged = if sort.by = [] then None else least (List.filter_map merged_with (snd (List.hd each))) in
        let apart = all (List.filter_map (fun (plain, _) -> least plain) each) ~sorted:false ~order:[] in
        (plain @ [ apart ], in_order @ Option.to_list merged)
    in
    { candidates = List.map Option.some candidates @ if is_apart then [ None ] else []; ways; last = (fun () -> []) }

(* Few documents are found through any index: that is what is expected of one, and no loss. *)
let few = 1000

(* So much takes far longer than to try one way, and so much that others are worth a thought that are hardly ever any good. *)
let doubtful = 4_000
let far_too_much = 50_000

(* what one step of a trial costs *)
let trying = 14

let followed ?(each = 0) ?(nulls = 0) ?(whole = false) ?instead (w : _ way) =
  let in_doubt = List.exists (fun s -> List.exists (fun v -> v.place <> None) s.values) w.through in
  { scans = w.through; nearest = None; text = None; merged = w.merged; sorted = w.sorted; loose = w.loose; each; nulls; exact = w.exact && not in_doubt; whole; instead }

(* the conditions that a document may be asked for, one after the other *)
let rec conditions = function
  | Selector.And l | Or l | Nor l -> List.fold_left (fun n node -> n + conditions node) 0 l
  | Field _ | Text _ | Doc _ -> 1

(* how many documents one looks at on this way for as much *)
let worth t (w : _ way) cost = cost / List.fold_left (fun most scan -> Int.max most (to_look_at t scan)) 1 w.through

(* it is over as soon as there are enough of them *)
let ends_early (w : _ way) = w.sorted || List.for_all (fun scan -> scan.sort_key.steady) w.through

let search t nodes sort ~reading =
  let by_entries = Option.map (fun by -> { by with alike = of_ranges by.alike }) t.by_entries in
  let t = { t with by_entries; costs = { t.costs with asked = t.costs.asked * Int.max 0 (conditions (And nodes) - 1) } } in
  let ways there reads = there.ways (costs t sort reads ~reading) in
  let with_last there (plain, in_order) =
    let plain = plain @ there.last () in
    let narrow = List.filter (fun w -> w.narrow) plain in
    in_order @ if narrow <> [] && t.documents < few then narrow else plain
  in
  let plan ?instead (w : _ way) = followed ?instead w ~whole:(nodes <> [] && not w.narrow) in
  (* The one that costs least to its end, or the other if there is more to win than to lose: it is left when it has cost as much as that, unless its end is not
     farther away then. *)
  let either (to_end, until_enough) ~surest ~soonest =
    let most = to_end surest and all = to_end soonest in
    if soonest == surest || is_certain soonest then plan soonest
    else if Int.min all (2 * most) - most > 2 * (most - until_enough soonest) then plan surest
    else if all <= 2 * most then plan soonest
    else plan soonest ~instead:(worth t soonest most, lazy (plan surest))
  in
  let best (to_end, until_enough) ways = (Option.get (least to_end ways), Option.get (least until_enough ways)) in
  let there = leading t sort nodes in
  let ((plain, in_order) as found) = ways there (guessed t) in
  (* No other way reads fewer documents, and to count there is none to read. Only if many of them are wanted it can be faster to take them as they lie. *)
  let are_few w = cost t (guessed t) ~reading w <= t.documents * (t.costs.lying + t.costs.asked) in
  let is_perfect w = is_certain w && w.narrow && (sort.by <> [] || sort.wanted < max_int || (not reading) || are_few w) in
  let one_that test = match List.find_opt test in_order with None -> List.find_opt test plain | found -> found in
  match match one_that (fun w -> w.sure) with None -> one_that is_perfect | sure -> sure with
  | Some w -> plan w
  | None -> (
    match with_last there found with
    | [] -> refuse_paths t nodes
    (* there is nothing to choose from, and too little to read to look for more *)
    | [ way ] when cost t (at_worst t) ~reading way <= doubtful -> plan way
    | all ->
      let (to_end, until_enough) as guess = costs t sort (guessed t) ~reading all in
      let surest, soonest = best guess all and to_try = List.length (List.filter is_asked all) in
      let at_most, _ = costs t sort (at_worst t) ~reading all in
      let most = Int.min (at_most soonest) (2 * at_most surest) in
      let can_be_better w = w != soonest && (is_asked w || (is_asked soonest && ((ends_early w && sort.wanted < max_int) || to_end w < most))) in
      let gaps = most > far_too_much in
      if (sort.wanted < max_int && is_certain soonest) || ((not gaps) && (most <= doubtful * to_try || not (List.exists can_be_better all))) then
        either guess ~surest ~soonest
      else
        (* the more there is to lose the longer *)
        let to_try = Int.max 1 (if gaps then List.length t.indexes else to_try) in
        let steps = Int.max 32 (Int.min 256 (most / (150 * to_try))) in
        let think () =
          let there = if gaps then leading ~gaps t sort nodes else there and reads = of_ranges (tried t ~steps) in
          (* it is only the best way for each branch that can be another one *)
          let ways = with_last there (ways there reads) in
          let found = costs t sort reads ~reading ways in
          let surest, soonest = best found ways in
          either found ~surest ~soonest
        in
        (* often enough of them are found while others would still think *)
        let thinking = trying * steps * to_try in
        if sort.wanted < max_int && ends_early soonest && until_enough soonest <= thinking then
          plan soonest ~instead:(worth t soonest thinking, lazy (think ()))
        else think ())

(* an index of texts that somebody insists on without a [$text] *)
let insisted_texts t =
  match t.indexes with [ index ] when t.insisted -> Option.map (fun (texts : Text_index.t) -> (index, texts)) (t.about index).spec.text | _ -> None

let searched words others sort =
  { scans = []; nearest = None; text = Some { words; others }; merged = false; sorted = List.for_all (fun (name, _) -> name == Scored.field) sort.by; loose = false;
    each = 0; nulls = 0; exact = Option.is_none others && Matcher.is_all words.Text_way.beside; whole = false; instead = None }

let rec choose t selector order ~reading ~wanted =
  let of_records ranges ~points ~backwards ~exact ~whole =
    alone ~exact ~whole { (scan Records [ run ranges ]) with points; backwards; certain = exact }
  in
  if Matcher.has_text selector then ignore (Text_way.index_of (fun i -> (t.about i).spec) t.indexes);
  match Matcher.id ?collation:t.collation selector with
  (* the most frequent query of all, which needs no thought *)
  | Some id when t.by_id && not (Sorter.natural order) -> of_records [ point (Key_codec.encode id) ] ~points:true ~backwards:false ~exact:true ~whole:false
  | _ -> (
    let nodes = Facts.conjuncts (Matcher.simplified selector) and sort = { by = Sorter.fields order; collation = Sorter.collation order; wanted } in
    match nodes with
    (* no document meets it *)
    | [ Or [] ] -> of_records [] ~points:true ~backwards:false ~exact:true ~whole:false
    | _ when Sorter.natural order || (nodes = [] && sort.by = [] && not t.insisted) ->
      of_records [ everything ] ~points:false ~backwards:(Sorter.backwards order) ~exact:(nodes = []) ~whole:(nodes <> [])
    | _ -> (
      match (Matcher.text selector, insisted_texts t) with
      | Some text, _ -> by_text t selector text sort ~reading
      | None, Some (index, texts) -> searched { index; search = texts.everything (); met = []; prefix = ""; beside = selector } None sort
      | None, None -> search t nodes sort ~reading))

(* There is one index for it, and one way. *)
and by_text t selector text sort ~reading =
  let words = Text_way.choose (fun i -> (t.about i).spec) t.indexes selector text in
  let others () =
    let selector = Matcher.with_text selector (Or []) in
    let find t = choose t selector Sorter.none ~reading ~wanted:max_int in
    (* where there are few documents any index is taken that there is *)
    if (find { t with documents = 0 }).whole then
      Refused.refuse 291 "Failed to produce a solution for TEXT under OR - other non-TEXT clauses under OR have to be indexed as well.";
    (selector, find t)
  in
  searched words (Option.map (fun _ -> others ()) text.around) sort

let to_read ?(wanted = max_int) t (plan : _ t) =
  let documents = function
    | Records -> fun n -> n * t.costs.lying
    | Entries _ when sorts_entries plan -> fun n -> n + ((if plan.exact then Int.min wanted n else entering ~wanted n) * t.costs.fetched)
    | Entries _ -> fun n -> n * t.costs.fetched
  in
  let read scan =
    let n = t.estimate scan in
    documents scan.source n + if plan.sorted then 0 else to_sort t.costs ~wanted n
  in
  List.fold_left (fun n scan -> n + read scan) 0 plan.scans

(* ---- one document of each group ------------------------------------------------------------------------------------ *)

(* what it costs to go from one group to the next, with the document, and to begin with the count of its entries *)
let jump = 100
let begun = 150

(* The groups lie in the index one after the other, up or down as the order wants it that they have in themselves. As they lie is by the
   [_id], or as the entries of one key come, if no other field is in between. *)
let group_by_group t ?collation nodes (one : Grouping.single) i =
  let { spec; arrays; _ } = t.about i in
  let natural = match one.order with [ ("$natural", dir) ] -> Some dir | _ -> None in
  let order =
    match natural with
    | Some dir -> if t.ties_by_id then [ ("_id", dir) ] else []
    | None -> List.filter (fun (name, _) -> not (List.mem name one.by)) one.order
  in
  let backwards =
    match (natural, order) with
    | Some dir, _ -> dir < 0
    | None, (name, dir) :: _ -> List.exists (fun (f : Key.field) -> String.equal f.name name && f.down <> (dir < 0)) spec.fields
    | None, [] -> false
  in
  let by = List.filter (fun (f : Key.field) -> List.mem f.name one.by) spec.fields in
  let is_plain (f : Key.field) arrays = arrays = 0 || one.elements || not (List.mem f.name one.by || List.mem_assoc f.name order) in
  let mask n (f : Key.field) = if List.mem f.name one.apart then 1 lsl n else 0 in
  let last = List.fold_left (fun (n, last) (f : Key.field) -> (n + 1, if List.mem f.name one.by then n else last)) (0, 0) spec.fields |> snd in
  (* an object or an array has no entry that is its value *)
  let has_groups =
    match spec.wildcard with
    | Some { part = Some { view = Values _; at = [ _ ]; _ }; _ } -> List.for_all (Int.equal 0) arrays
    | Some { part = Some { view = Beginning; _ }; before; _ } -> last < before
    | Some _ -> false
    | None -> true
  in
  let is_counted (w : _ way) scan = w.exact && (not scan.once) && List.for_all (Int.equal 0) (List.filteri (fun n _ -> n <= last) arrays) in
  let through (w : _ way) =
    match w.through with
    | [ ({ source = Entries _; runs = [ _ ]; turns = 0; _ } as scan) ]
      when (not w.merged) && (not (natural <> None && w.loose)) && ((not one.counted) || is_counted w scan) ->
      let anything (f : Key.field) = { turned = f.down; within = []; place = None } in
      let values = if scan.values = [] then List.map anything spec.fields else scan.values in
      Some ({ w with through = [ { scan with once = false; values } ] }, last + 1, List.fold_left ( lor ) 0 (List.mapi mask spec.fields))
    | _ -> None
  in
  if List.compare_lengths by one.by <> 0 || (not has_groups) || not (List.for_all2 is_plain spec.fields arrays) then []
  else
    let there = if one.elements then List.map (fun name -> Selector.Field (name, Exists)) one.by else [] in
    let sort = { by = List.map (fun (f : Key.field) -> (f.name, if f.down <> backwards then -1 else 1)) by @ order; collation; wanted = max_int } in
    let costs = costs t sort (guessed t) ~reading:true in
    List.filter_map through (snd ((leading { t with indexes = [ i ] } sort (there @ nodes)).ways costs))

let one_of_each t ?collation ?(most = max_int) selector one ~other =
  let in_an_order = Matcher.near selector = None && (not (Matcher.has_text selector)) && Option.is_none (insisted_texts t) in
  let nodes = Facts.conjuncts (Matcher.simplified selector) and all = Int.min most (to_read t other) in
  if all < jump || not in_an_order then None
  else
    let facts, _ = Facts.of_nodes nodes in
    let found = List.concat_map (group_by_group t ?collation nodes one) (List.concat_map (parts_of t facts) t.indexes) in
    let least = least (cost t (guessed t) ~reading:true) (List.map (fun (w, _, _) -> w) found) in
    (* what counts whole leaves takes next to nothing for each entry *)
    let counting = sum (fun scan entries -> if asked scan = 0 then Once.get entries / 16 else t.costs.tested * Once.get entries) in
    let enough w = if one.counted then (all - counting w) / (jump + begun) else all / jump in
    let plan (w : _ way) =
      let _, each, nulls = List.find (fun (other, _, _) -> other == w) found in
      if enough w <= 0 then None else Some (followed w ~each ~nulls ~instead:(enough w, Lazy.from_val other))
    in
    Option.bind least plan

(* ---- from near to far --------------------------------------------------------------------------------------------- *)

let is_of_places t i = List.exists (fun (f : Key.field) -> f.is_place) (t.about i).spec.fields

(* What an index can do for a [$near], and on how many values it begins there, if one is known of each field before the place. As with
   MongoDB it is none for it if nothing is said of the first one. *)
let toward t nodes (near : Matcher.near) i =
  let { spec; _ } as about = t.about i and facts, all = Facts.of_nodes nodes in
  let is_near (f : Key.field) = f.is_place && String.equal f.name near.field in
  match List.find_index is_near spec.fields with
  | Some at when Geo.is_measured_on spec.frame near.centre && has_all facts spec ->
    let same, beside = List.partition (fun (f : Facts.t) -> String.equal f.name near.field) facts in
    let c = candidate t (beside, all && List.compare_length_with same 1 = 0) (Entries i) about ~partly:true ~given:(given spec) ~id:(behind_values t (of_id t facts) []) in
    let before = List.filteri (fun i _ -> i < at) (List.map snd c.columns) in
    if (match before with Anything :: _ -> true | _ -> false) then None
    else
      let begins = List.for_all (function One _ | Points { leads = true } -> true | _ -> false) before in
      let points = spec.frame.on_plane || List.nth about.arrays at = 0 in
      let ranges = List.concat_map all_ranges c.scan.runs in
      let known = List.length (List.filter (( <> ) Anything) (List.map snd c.columns)) in
      Some ((c.exact, begins, at, known), { index = i; begins = ranges; beside = c.scan.values; frame = spec.frame; points; certain = c.exact })
  | _ -> None

let by_nearest ?instead way =
  { scans = []; nearest = Some way; text = None; merged = false; sorted = true; loose = false; each = 0; nulls = 0; exact = true; whole = false; instead }

let towards t selector i =
  let nodes = Facts.conjuncts (Matcher.simplified selector) in
  match Option.bind (Matcher.near selector) (fun near -> toward t nodes near i) with Some ((_, true, _, _), way) -> Some (by_nearest way) | _ -> None

let nothing_near () = Refused.refuse 291 "unable to find index for $geoNear query"

(* The nearest documents first, and if there are not enough among the first of them another index can know better which ones match. *)
let from_near_to_far t nodes (near : Matcher.near) ~wanted =
  let ways = List.filter_map (toward t nodes near) t.indexes in
  if ways = [] then nothing_near ();
  match List.sort (fun (a, _) (b, _) -> compare b a) (List.filter (fun ((_, begins, _, _), _) -> begins) ways) with
  | [] -> search t nodes unsorted ~reading:true
  | (_, way) :: _ ->
    if way.certain || t.insisted then by_nearest way
    else
      let others = { t with indexes = List.filter (fun i -> not (is_of_places t i)) t.indexes } in
      let other = search others nodes unsorted ~reading:true in
      let most = to_read t other in
      if wanted < most / t.costs.fetched then by_nearest way ~instead:(most / t.costs.fetched, Lazy.from_val other)
      else if wanted < max_int then other
      else
        let there = candidate t (Facts.of_nodes nodes) (Entries way.index) (t.about way.index) ~partly:true ~given:(fun _ -> false) ~id:[] in
        let is_near (c, known) = c.field.is_place && known <> Anything in
        if (not (List.exists is_near there.columns)) || Once.get there.entries * t.costs.fetched <= most then by_nearest way else other

let choose_near t selector order ~reading ~wanted =
  let usual () = choose t selector order ~reading ~wanted in
  match Matcher.near selector with
  | Some near when not (Sorter.natural order) -> (
    match Facts.conjuncts (Matcher.simplified selector) with
    | [ Or [] ] -> usual ()
    | nodes when reading && Sorter.fields order = [] -> from_near_to_far t nodes near ~wanted
    | nodes -> if List.for_all (fun i -> Option.is_none (toward t nodes near i)) t.indexes then nothing_near (); usual ())
  | _ -> usual ()

(* ---- told ---------------------------------------------------------------------------------------------------------- *)

let rec explain t { scans; nearest; text; merged; each; _ } : Bson.t =
  let stage scan : Bson.t =
    let direction : Bson.t = String (if scan.backwards then "backward" else "forward") in
    match scan.source with
    | Records when is_everything scan -> Document [ ("stage", String "COLLSCAN"); ("direction", direction) ]
    | Records -> Document [ ("stage", String "IDHACK") ]
    | Entries i ->
      let { spec; arrays; _ } = t.about i in
      let name = if each > 0 then "DISTINCT_SCAN" else if spec.kind = Columns then "COLUMN_SCAN" else "IXSCAN" in
      Document
        [ ("stage", String name); ("keyPattern", spec.keys); ("indexName", String spec.name);
          ("isMultiKey", Bool (List.exists (( <> ) 0) arrays)); ("isUnique", Bool (Key.is_unique spec)); ("isSparse", Bool spec.sparse);
          ("isPartial", Bool (spec.partial <> None)); ("direction", direction) ]
  in
  let either stages : Bson.t = Document [ ("stage", String "OR"); ("inputStages", Array stages) ] in
  match (nearest, scans) with
  | _ when Option.is_some text -> (
    let { words; others } = Option.get text in
    let { spec; _ } = t.about words.index in
    let stage : Bson.t = Document [ ("stage", String "TEXT_MATCH"); ("indexName", String spec.name); ("parsedTextQuery", words.search.explained ()) ] in
    match others with None -> stage | Some (_, plan) -> either [ stage; explain t plan ])
  | Some { index; frame; _ }, _ ->
    let { spec; _ } = t.about index in
    Document [ ("stage", String (if frame.on_plane then "GEO_NEAR_2D" else "GEO_NEAR_2DSPHERE")); ("keyPattern", spec.keys); ("indexName", String spec.name) ]
  | None, [ s ] -> stage s
  | None, l when merged -> Document [ ("stage", String "SORT_MERGE"); ("inputStages", Array (List.map stage l)) ]
  | None, l -> either (List.map stage l)
