open Burrow
open Query

type asked = {
  ns : string;
  kind : Kind.t;
  on_id : Key.spec;
  vars : Vars.t;
  selector : Bson.t;
  sort : Bson.t;
  skip : int;
  limit : int option;
  fields : Bson.t;
  hint : string option;
  min : Bson.t option;
  max : Bson.t option;
  scored : bool;
}

type plan = Plan.about Plan.t
type work = { looks : Effort.look list; given : int }
type change = Update of { upsert : bool } | Delete of { multi : bool }

type t = {
  stage : string;
  express : bool;
  filter : Bson.t;
  about : (string * Bson.t) list;
  first : (string * Bson.t) list;  (* what is counted in this stage, before that and behind it *)
  counts : (string * Bson.t) list;
  steps : int;
  given : int;
  keys : int;
  documents : int;
  uses : (string * Bson.t) option;  (* the name of an index and its keys, or none for a scan without one *)
  ended : bool;  (* it has no more, and was not left before *)
  inputs : t list;
}

let nothing = Bson.Document []
let number n = Bson.Int n

let stage ?(express = false) ?(filter = nothing) ?(first = []) ?(counts = []) ?steps ?(keys = 0) ?(documents = 0) ?uses ?(inputs = []) ~given stage about =
  { stage; express; filter; about; first; counts; steps = Option.value ~default:given steps; given; keys; documents; uses; ended = true; inputs }

let above name ?counts ~given about input = stage name about ?counts ~given ~steps:input.given ~inputs:[ input ]
let matcher asked = Matcher.compile ~vars:asked.vars asked.selector
let conditions asked = Parsed.conditions ?collation:asked.vars.collation asked.selector
let eof why = stage "EOF" [ ("type", Bson.String why) ] ~given:0
let absent = eof "nonExistentNamespace"

(* ---- the scans ------------------------------------------------------------------------------------------- *)

let direction backwards = ("direction", Bson.String (if backwards then "backward" else "forward"))

let is_id (spec : Key.spec) = Bson.equal spec.keys Key.id.keys

let is_text (index : Plan.about) = Option.is_some index.spec.text
let is_multikey (index : Plan.about) = is_text index || List.exists (( <> ) 0) index.arrays

(* of an index on [$**] a document has an entry for each of its paths *)
let has_several (index : Plan.about) =
  is_multikey index || match Key.part index.spec with Some { view = Below _ | Beginning; _ } | Some { at = _ :: _ :: _; _ } -> true | _ -> false

(* the paths that lead to an array: [arrays] has a bit for each of the names *)
let paths_of (f : Key.field) arrays =
  let rec go before bit = function
    | [] -> []
    | name :: names ->
      let path = if before = "" then name else before ^ "." ^ name in
      (if arrays land bit <> 0 then [ Bson.String path ] else []) @ go path (2 * bit) names
  in
  (f.name, Bson.Array (go "" 1 (String.split_on_char '.' f.name)))

let described ({ spec; arrays; _ } as index : Plan.about) =
  let has_paths = not (is_id spec || spec.kind = Hashed || spec.kind = Plane || is_text index) in
  [ ("keyPattern", spec.keys); ("indexName", Bson.String spec.name) ]
  @ Option.fold ~none:[] ~some:(fun c -> [ ("collation", Collation.to_bson c) ]) spec.collation
  @ [ ("isMultiKey", Bson.Bool (is_multikey index)) ]
  @ (if not has_paths then [] else [ ("multiKeyPaths", Bson.Document (List.map2 paths_of spec.fields arrays)) ])
  @ [ ("isUnique", Bson.Bool (Key.is_unique spec)); ("isSparse", Bool spec.sparse); ("isPartial", Bool (spec.partial <> None)); ("indexVersion", Int 2) ]

(* MongoDB shows no bounds of a scan from one key to another, and asks all of each document then. Of a time series it is the buckets that are looked
   for. *)
let has_keys asked = asked.min <> None || asked.max <> None

let bounds_of asked selector =
  let known = ref [] in
  let places (index : Plan.about) =
    match (List.assq_opt index.spec !known, asked.kind) with
    | Some places, _ -> places
    | None, kind ->
      let places =
        match kind with
        | Series series -> Index_bounds.places ~told:Bucket_query.told index.spec (Bucket_query.maybe series selector)
        | _ -> Index_bounds.places index.spec selector
      in
      known := (index.spec, places) :: !known;
      places
  in
  fun (index : Plan.about) scan -> if has_keys asked then Index_bounds.none else Index_bounds.of_scan (places index) index.spec scan

(* Where an index is of no use for what is asked, MongoDB has the conditions as they were read. *)
let filter asked (plan : plan) rest =
  if plan.exact && not (has_keys asked) then nothing
  else if asked.hint <> None && List.for_all Plan.is_everything plan.scans then rest ()
  else Parsed.by_path (rest ())

(* from one value to the next, with a document for each of them *)
let distinct_scan (index : Plan.about) bounds ~backwards ~entries ~documents ~given =
  let spec = index.spec in
  stage "DISTINCT_SCAN" ~steps:entries ~given ~keys:entries ~documents ~uses:(spec.name, spec.keys)
    ~counts:[ ("keysExamined", number entries); ("docsExamined", number documents) ]
    (described index @ [ ("isFetching", Bson.Bool true); direction backwards; ("indexBounds", Index_bounds.shown bounds) ])

(* whether all that is read of an index on [$**] is of this path, or some of it, for a number in it can be a name or lead into an array *)
let has_path (index : Plan.about) field =
  match Key.part index.spec with Some { view = Values path | Below path; at = [ _ ]; _ } -> String.equal path field | _ -> false

let is_one_of_several (index : Plan.about) field =
  match Key.part index.spec with Some { view = Values path | Below path; at = _ :: _ :: _; _ } -> String.equal path field | _ -> false

(* Whether the entries of an index say all that a condition asks, so that nobody has to look at the document for it. Those of a time series do not say it
   of each measurement. *)
let said asked (index : Plan.about) bounds (condition : Bson.t) =
  match (asked.kind, condition) with
  | Series _, _ -> false
  | _, Document [ (field, Document [ ("$exists", yes) ]) ] when Expr.truthy yes && Key.part index.spec <> None -> has_path index field
  | _, Document [ (field, _) ] when is_one_of_several index field -> false
  | _, Document [ (field, _) ] when Index_bounds.narrows bounds field ->
    let matcher = Matcher.compile ~vars:asked.vars condition in
    let spec = if Index_bounds.hides bounds field then asked.on_id else Key.spec ~name:field ?collation:index.spec.collation (Bson.doc [ (field, Int 1) ]) in
    let alone : _ Plan.collection =
      { collation = None; indexes = [ spec ]; about = (fun spec -> { spec; arrays = [ 0 ]; cut = false }); insisted = false; by_id = false; long_ids = false; ties_by_id = false;
        as_inserted = false; by_entries = None; on_path = (fun _ _ -> None); documents = 0; estimate = (fun _ -> 1); tried = (fun _ ~entries:_ ~steps:_ -> { read = 1; fit = 1 });
        costs = { lying = 1; tested = 1; fetched = 1; asked = 1; placed = 1; compared = 1; sorted = 1 } }
    in
    let plan = Plan.choose alone matcher Sorter.none ~reading:true ~wanted:max_int in
    (* of an array each entry is another element, and only one of the conditions is met by those that are read *)
    let is_the_one () =
      let known = Index_bounds.places spec matcher in
      List.for_all (fun scan -> Index_bounds.(same field (of_scan known spec scan)) bounds) plan.scans
    in
    let has_arrays = List.exists2 (fun (f : Key.field) arrays -> f.name = field && arrays <> 0) index.spec.fields index.arrays in
    plan.exact && ((not has_arrays) || is_the_one ())
  | _ -> false

let rest_of asked index bounds conditions = Parsed.together (List.filter (fun c -> not (said asked index bounds c)) conditions)

(* A document that has several entries is given once. What the entries say of the [_id] is a filter here, for the bounds do not have it. So is an [$or] that
   they are [sure] of, if the bounds do not say which value of one field goes with which of another. *)
let index_scan ?(conditions = []) ?(sure = false) asked (index : Plan.about) bounds ~backwards ~read ~given =
  let spec = index.spec in
  let counts =
    [ ("keysExamined", number read); ("seeks", number 1); ("dupsTested", number (if has_several index then read else 0)); ("dupsDropped", number (read - given));
      ("peakTrackedMemBytes", number 0) ]
  in
  let is_hidden : Bson.t -> bool = function
    | Document [ ("$or", _) ] -> sure && not (Index_bounds.is_plain bounds)
    | Document [ (field, _) ] as condition -> Index_bounds.hides bounds field && said asked index bounds condition
    | _ -> false
  in
  let filter = Parsed.by_path (Parsed.together (List.filter is_hidden conditions)) in
  stage "IXSCAN" ~filter ~counts ~steps:read ~given ~keys:read ~uses:(spec.name, spec.keys)
    (("nss", Bson.String asked.ns) :: described index @ [ direction backwards; ("indexBounds", Index_bounds.shown bounds) ])

(* [entries] of each run, scan by scan *)
type read = { entries : int array; looked_at : int; matched : int }

let given_of work = Option.fold ~none:0 ~some:(fun (work : work) -> work.given) work

let look_of plan = function
  | [] -> None
  | (first : Effort.look) :: _ as looks -> List.find_opt (fun (look : Effort.look) -> look.uuid = first.uuid && Effort.alike look.plan plan) looks

let read_of plan work =
  match Option.bind work (fun work -> look_of plan work.looks) with
  | Some look -> { entries = look.Effort.passed; looked_at = look.documents; matched = look.matched }
  | None -> { entries = Array.make (Effort.places plan) 0; looked_at = 0; matched = 0 }

let all_entries read = Array.fold_left ( + ) 0 read.entries

let fetched asked ?(filter = nothing) read input =
  let documents = read.looked_at in
  stage "FETCH" ~filter ~given:read.matched ~steps:documents ~documents ~inputs:[ input ]
    ~counts:[ ("docsExamined", number documents); ("alreadyHasObj", number 0) ]
    [ ("nss", Bson.String asked.ns) ]

(* those that an input has given, which are looked at once more for what else is asked *)
let asked_again asked rest ~given input =
  let documents = number input.given in
  if rest = [] then input
  else
    { (above "FETCH" [ ("nss", Bson.String asked.ns) ] input ~given ~counts:[ ("docsExamined", documents); ("alreadyHasObj", documents) ]) with
      filter = Parsed.by_path (Parsed.together rest) }

(* A document that several have found is given once. *)
let joined ?(tested = true) name about inputs ~given =
  let together = List.fold_left (fun n input -> n + input.given) 0 inputs in
  let tested, dropped = if tested then (together, max 0 (together - given)) else (0, 0) in
  stage name about ~given ~steps:together ~counts:[ ("dupsTested", number tested); ("dupsDropped", number dropped) ] ~inputs

let whole_collection asked ?(clustered = false) ~filter ~backwards ~bounds read =
  let documents = max read.looked_at read.matched in
  stage (if clustered then "CLUSTERED_IXSCAN" else "COLLSCAN") ~filter ~given:read.matched ~steps:documents ~documents
    ~counts:[ ("docsExamined", number documents) ]
    ([ ("nss", Bson.String asked.ns); direction backwards ] @ bounds)

(* The documents lie in the order of their [_id]: reading them so is what MongoDB does with the index that it has on it. *)
let id_index asked = { Plan.spec = asked.on_id; arrays = [ 0 ]; cut = false }

let by_id asked (plan : plan) = asked.hint = Some Key.id.name || match asked.sort with Bson.Document (("_id", _) :: _) -> plan.sorted | _ -> false
let is_clustered asked = match asked.kind with Clustered _ -> true | _ -> false

(* from and to which [_id], with an end that is open as the largest or smallest number *)
let records bounds =
  let numeric : Bson.t -> Bson.t = function Min_key -> Float neg_infinity | Max_key -> Float infinity | v -> v in
  match Index_bounds.ends bounds with
  | [ (_, (from, _), (upto, _)) ] ->
    let low, high = if Bson.compare from upto <= 0 then (from, upto) else (upto, from) in
    [ ("minRecord", numeric low); ("maxRecord", numeric high) ]
  | _ -> []

let of_records asked (plan : plan) (scan : _ Plan.scan) read =
  let index = id_index asked and backwards = scan.backwards in
  let bounds = bounds_of asked (matcher asked) index scan in
  let selected = Parsed.together (conditions asked) in
  if is_clustered asked then
    if Plan.is_everything scan then whole_collection asked ~filter:selected ~backwards ~bounds:[] read
    else whole_collection asked ~clustered:true ~filter:(if plan.exact then nothing else selected) ~backwards ~bounds:(records bounds) read
  else if Plan.is_everything scan && not (by_id asked plan) then whole_collection asked ~filter:selected ~backwards ~bounds:[] read
  else
    let filter = filter asked plan (fun () -> rest_of asked index bounds (conditions asked)) and entries = all_entries read in
    fetched asked ~filter read (index_scan asked index bounds ~backwards ~read:entries ~given:entries)

(* ---- from near to far ------------------------------------------------------------------------------------ *)

(* MongoDB looks at one ring after the other, each with a scan of its own. Here it is one search, which ends as soon as there are enough. *)
let approached asked (n : Plan.about Plan.nearest) read =
  let selector = matcher asked and conditions = conditions asked and spec = n.index.spec and entries = all_entries read in
  let bounds =
    Index_bounds.(of_scan (places spec selector)) spec
      { (Plan.scan (Entries n.index) [ Plan.run n.begins ]) with values = n.beside; certain = n.certain }
  in
  let scan = index_scan asked n.index bounds ~conditions ~backwards:false ~read:entries ~given:(min entries read.looked_at) in
  let input = fetched asked { read with matched = read.looked_at } scan in
  let rest = List.filter (fun c -> not (Parsed.is_near c || said asked n.index bounds c)) conditions in
  let given = if rest = [] then read.matched else read.looked_at in
  let interval ({ centre; _ } : Matcher.near) =
    Bson.doc
      [ ("minDistance", Float centre.min); ("maxDistance", Float centre.max); ("maxInclusive", Bool true); ("nBuffered", number read.looked_at); ("nReturned", number given) ]
  in
  let near =
    stage (if n.frame.on_plane then "GEO_NEAR_2D" else "GEO_NEAR_2DSPHERE") ~given ~steps:entries ~inputs:[ input ]
      ~counts:[ ("searchIntervals", Array (List.map interval (Option.to_list (Matcher.near selector)))) ]
      [ ("nss", Bson.String asked.ns); ("keyPattern", spec.keys); ("indexName", String spec.name); ("indexVersion", Int 2) ]
  in
  asked_again asked rest { near with ended = rest = [] } ~given:read.matched

let is_or = function Bson.Document [ ("$or", _) ] -> true | _ -> false
let index_of asked (scan : _ Plan.scan) = match scan.source with Entries index -> index | Records -> id_index asked

(* the scans, each with what was read of its runs *)
let shares (plan : plan) read =
  let share at (scan : _ Plan.scan) = let n = List.length scan.runs in (at + n, (scan, Array.to_list (Array.sub read.entries at n))) in
  snd (List.fold_left_map share 0 plan.scans)

(* A mongod merges no more than these. Of thousands nobody reads each. *)
let most_apart = 200

let each_run ((scan : _ Plan.scan), passed) = List.map2 (fun run n -> ({ scan with runs = [ run ] }, [ n ])) scan.runs passed

(* several values of one field, each looked up by itself *)
let as_one = function
  | ((first : Plan.about Plan.scan), _) :: _ :: _ as shares when List.for_all (fun ((s : _ Plan.scan), _) -> s.source = first.source) shares ->
    [ ({ first with runs = List.concat_map (fun ((s : _ Plan.scan), _) -> s.runs) shares }, List.concat_map snd shares) ]
  | shares -> shares

(* the branches of an [$or], if there is a scan for each of them *)
let branches_of asked conditions scans =
  let of_either : Bson.t -> Bson.t list list option = function
    | Document [ ("$or", Array branches) ] when List.compare_lengths branches scans = 0 -> Some (List.map (Parsed.conditions ?collation:asked.vars.collation) branches)
    | _ -> None
  in
  List.find_map of_either conditions

(* What the entries do not say of a document that some of several scans found: what is asked beside the [$or], and the [$or] if they
   do not say all of it. *)
let rest_of_either asked conditions scans =
  let is_said (index, bounds, _) branch = rest_of asked index bounds branch = nothing in
  let left condition = match branches_of asked [ condition ] scans with Some branches -> not (List.for_all2 is_said scans branches) | None -> true in
  Parsed.together (List.filter left conditions)

let by_scans asked (plan : plan) read =
  let bounds_of = bounds_of asked (matcher asked) and conditions = conditions asked and shares = shares plan read in
  let is_alone = List.compare_length_with shares 1 = 0 in
  let of_index ?sure conditions ((scan : _ Plan.scan), passed) =
    let index = index_of asked scan and entries = List.fold_left ( + ) 0 passed in
    let bounds = bounds_of index scan in
    let given = if has_several index && is_alone then min entries (if Plan.sorts_entries plan then read.matched else read.looked_at) else entries in
    (index, bounds, index_scan asked index bounds ~conditions ?sure ~backwards:scan.backwards ~read:entries ~given)
  in
  let several name about scans =
    joined name about (List.map (fun (_, _, input) -> input) scans) ~tested:(not is_alone) ~given:(max read.looked_at read.matched)
  in
  let filter = filter asked plan in
  match if plan.merged || List.exists is_or conditions then shares else as_one shares with
  | [ (({ source = Records; _ } as scan), _) ] -> of_records asked plan scan read
  | [ (scan, _) ] when plan.each > 0 ->
    let index = index_of asked scan in
    let bounds = bounds_of index scan in
    distinct_scan index bounds ~backwards:scan.backwards ~entries:(all_entries read) ~documents:read.looked_at ~given:read.matched
  | [ share ] when not plan.merged ->
    let index, bounds, input = of_index conditions share ~sure:plan.exact in
    fetched asked ~filter:(filter (fun () -> rest_of asked index bounds conditions)) read input
  | shares ->
    let each, sure =
      match branches_of asked conditions shares with
      | Some branches -> (List.map (( @ ) conditions) branches, false)
      | None -> (List.map (Fun.const conditions) shares, plan.exact)
    in
    let scans = List.map2 (of_index ~sure) each shares in
    let merged () =
      let runs = List.fold_left (fun n ((scan : _ Plan.scan), _) -> n + List.length scan.runs) 0 shares in
      let runs_of conditions share = List.map (of_index ~sure conditions) (if runs > most_apart then [ share ] else each_run share) in
      several "SORT_MERGE" [ ("sortPattern", asked.sort) ] (List.concat (List.map2 runs_of each shares))
    in
    let input = if plan.merged then merged () else several "OR" [] scans in
    let rest () = match scans with [ (index, bounds, _) ] -> rest_of asked index bounds conditions | _ -> rest_of_either asked conditions scans in
    fetched asked ~filter:(filter rest) read input

(* ---- a text ------------------------------------------------------------------------------------------------- *)

let no_spills = List.map (fun name -> (name, number 0)) [ "spills"; "spilledRecords"; "spilledBytes"; "spilledDataStorageSize"; "peakTrackedMemBytes" ]

(* Each word is a scan. The documents that have one of them are looked at for the phrases and for what is excluded, and here for everything else
   that is asked at the same time: so which of both has refused one is not known. *)
let with_words asked ({ index; search; met; _ } : Plan.about Text_way.t) conditions read ~matched =
  let documents = read.looked_at in
  let found = max documents matched in
  let scan at = let read = read.entries.(at) in index_scan asked index Index_bounds.none ~backwards:true ~read ~given:read in
  let scans = match List.init search.words scan with [] -> [ eof "predicateEvalsToFalse" ] | scans -> scans in
  let input =
    if asked.scored then
      stage "TEXT_OR" [] ~given:found ~steps:(all_entries read) ~documents ~inputs:scans
        ~counts:([ ("docsExamined", number documents); ("usedDisk", Bson.Bool false) ] @ no_spills)
    else fetched asked { read with matched = found } (match scans with [ scan ] -> scan | scans -> joined "OR" [] scans ~given:found)
  in
  let is_met condition = List.exists (fun (field, v) -> Bson.equal condition (Parsed.on field "$eq" v)) met in
  let rest = List.filter (fun condition -> not (Parsed.is_text condition || is_met condition)) conditions in
  let given = if rest = [] then matched else found in
  let about =
    [ ("nss", Bson.String asked.ns); ("indexPrefix", Document met); ("indexName", String index.spec.name); ("parsedTextQuery", search.explained ());
      ("textIndexVersion", List.assoc "textIndexVersion" index.spec.options) ]
  in
  stage "TEXT_MATCH" about ~given ~steps:input.steps ~keys:read.entries.(search.words) ~counts:[ ("docsRejected", number (found - given)) ] ~inputs:[ input ]
  |> asked_again asked rest ~given:matched

(* What insists on an index of texts for something else reads all of it. *)
let through_all asked (index : Plan.about) read =
  let entries = all_entries read in
  fetched asked ~filter:(Parsed.together (conditions asked)) read (index_scan asked index (Index_bounds.whole index.spec) ~backwards:false ~read:entries ~given:entries)

let searched asked ({ words; others } : Plan.about Plan.searched) work read =
  let is_the_either : Bson.t -> bool = function Document [ ("$or", _) ] as condition -> Text_index.is_asked_in condition | _ -> false in
  match (others, List.partition is_the_either (conditions asked)) with
  | Some (_, plan), ([ Document [ (_, Array branches) ] ], beside) ->
    let conditions = List.concat_map Parsed.apart (List.filter Text_index.is_asked_in branches) in
    let texts = with_words asked words conditions read ~matched:read.matched in
    let others = by_scans { asked with selector = Parsed.without_text asked.selector; sort = nothing } plan (read_of plan work) in
    let is_new condition = not (List.exists (Bson.equal condition) beside) in
    let inputs, documents =
      match { others with filter = Parsed.together (List.filter is_new (Parsed.apart others.filter)) } with
      | { stage = "FETCH"; filter; inputs = [ { stage = "OR"; inputs; _ } ]; documents; _ } when filter = nothing -> (inputs, documents)
      | { stage = "FETCH"; filter; inputs; documents; _ } when filter = nothing -> (inputs, documents)
      | other -> ([ other ], 0)
    in
    let given = max (given_of work) (max texts.given others.given) in
    fetched asked ~filter:(Parsed.by_path (Parsed.together beside)) { read with looked_at = documents; matched = given } (joined "OR" [] (texts :: inputs) ~given)
  | _, (_, conditions) -> with_words asked words conditions read ~matched:(max read.matched (given_of work))

(* An index that has the values of some fields side by side. It has a row for each document, and only some of these are looked at, or none. If it tells
   which ones are the first in an order, those are. *)
let columns_of (plan : plan) = match plan.scans with [ { source = Entries ({ spec = { kind = Columns; _ }; _ } as index); _ } ] -> Some index | _ -> None

let column_scan asked ({ spec; _ } : Plan.about) read =
  let rows = all_entries read and documents = read.looked_at in
  stage "COLUMN_SCAN" ~filter:(Parsed.together (conditions asked)) ~given:read.matched ~steps:rows ~keys:rows ~documents ~uses:(spec.name, spec.keys)
    ~counts:[ ("keysExamined", number rows); ("docsExamined", number documents) ]
    [ ("nss", Bson.String asked.ns); ("keyPattern", spec.keys); ("indexName", String spec.name) ]

let scanned asked (plan : plan) work read =
  match (plan, columns_of plan) with
  | _, Some index when Plan.sorts_entries plan -> fetched asked read (column_scan asked index { read with looked_at = 0 })
  | _, Some index -> column_scan asked index read
  | { nearest = Some nearest; _ }, _ -> approached asked nearest read
  | { text = Some { words; _ }; _ }, _ when not (Text_index.is_asked_in asked.selector) -> through_all asked words.index read
  | { text = Some text; _ }, _ -> searched asked text work read
  | _ -> by_scans asked plan read

(* MongoDB plans each branch by itself if there is nothing beside the [$or]. *)
let planned_apart asked input =
  match conditions asked with [ either ] when is_or either && asked.hint = None -> above "SUBPLAN" [] input ~given:input.given | _ -> input

(* ---- the express way --------------------------------------------------------------------------------------- *)

let plain_fields fields =
  let is_plain (name, (v : Bson.t)) = (not (String.contains name '.')) && match v with Bool _ | Int _ | Int64 _ | Float _ -> true | _ -> false in
  List.for_all is_plain (Bson.fields fields)

(* one value of a field, which is one entry of an index at most *)
let one_value asked =
  match conditions asked with
  | [ Document [ (_, Document [ ("$eq", (Null | Array _ | Regex _)) ]) ] ] -> None
  | [ Document [ (field, Document [ ("$eq", _) ]) ] ] when asked.skip = 0 && asked.hint = None -> Some field
  | _ -> None

let on_express asked (plan : plan) =
  match (one_value asked, plan.scans) with
  | Some "_id", [ { source = Records; points = true; runs = [ { ranges = [ _ ]; _ } ]; _ } ] -> Some (id_index asked).spec
  | Some field, [ { source = Entries { spec = { fields = [ f ]; kind = Ordered; _ } as spec; _ }; runs = [ { ranges = [ _ ]; _ } ]; _ } ]
    when String.equal f.name field && (field = "_id" || (asked.sort = nothing && (spec.unique || asked.limit = Some 1))) -> Some spec
  | _ -> None

let named (spec : Key.spec) = [ ("keyPattern", Bson.String (Message.value spec.keys)); ("indexName", Bson.String spec.name) ]

let express name asked (spec : Key.spec) ~fields ~counts ~given read =
  let keys = if is_clustered asked then 0 else all_entries read in
  let documents = read.looked_at in
  let counted = [ ("keysExamined", number keys); ("docsExamined", number documents); ("nReturned", number given) ] in
  stage name ~express:true ~counts:(counted @ counts) ~given ~keys ~documents ~uses:(spec.name, spec.keys) ((if is_clustered asked then [] else named spec) @ fields)

(* ---- the order, and which of them ----------------------------------------------------------------------------- *)

(* a score has no name in the documents *)
let pattern sort =
  let part i = function _, (Bson.Document [ ("$meta", _) ] as score) -> (Printf.sprintf "$computed%d" i, score) | part -> part in
  Bson.Document (List.mapi part (Bson.fields sort))

let sorted asked ~given ?(simple = true) input =
  let most = Option.map (Num.sum asked.skip) asked.limit in
  let about =
    [ ("sortPattern", pattern asked.sort); ("memLimit", number (100 * 1024 * 1024)) ]
    @ (match most with Some n -> [ ("limitAmount", number n) ] | None -> [])
    @ [ ("type", Bson.String (if simple && not asked.scored then "simple" else "default")) ]
  in
  above "SORT" about input ~given:(match most with Some n -> min n input.given | None -> max given input.given)
    ~counts:([ ("totalDataSizeSorted", number 0); ("usedDisk", Bson.Bool false) ] @ no_spills)

let projected ?(simple = true) asked input =
  let name = if simple && plain_fields asked.fields then "PROJECTION_SIMPLE" else "PROJECTION_DEFAULT" in
  above name [ ("transformBy", asked.fields) ] input ~given:input.given

(* whether the fields that sort are still there when the others are left out *)
let keeps_order asked =
  plain_fields asked.fields
  &&
  let projection = Projection.compile asked.fields in
  List.for_all (fun (name, _) -> Projection.(fate projection (Path.top name) = Stays)) (Bson.fields asked.sort)

let skipped asked input = above "SKIP" [ ("skipAmount", number asked.skip) ] input ~given:(max 0 (input.given - asked.skip))

(* nobody asks for more once there are enough, so those below do not know whether they have come to their end *)
let rec left t = { t with ended = false; inputs = (if t.stage = "SORT" then t.inputs else List.map left t.inputs) }
let enough input = { input with inputs = List.map left input.inputs }
let limited n input = let t = above "LIMIT" [ ("limitAmount", number n) ] input ~given:(min n input.given) in if input.given >= n then enough t else t

(* MongoDB sorts what a text search has found by the score as well *)
let is_sorted asked (plan : plan) = (plan.sorted && Option.is_none plan.text) || asked.sort = nothing || Hint.is_natural asked.sort

(* no document is fetched to be passed over *)
let before_fetch t f = match t with { inputs = [ found ]; _ } -> let found = f found in { t with given = found.given; steps = found.given; inputs = [ found ] } | _ -> f t
let skip_first asked t = match t with { stage = "FETCH"; filter; _ } when filter = nothing -> before_fetch t (skipped asked) | _ -> skipped asked t

let ordered asked ?simple (plan : plan) ~given input =
  let project = asked.fields <> nothing and skip t = if asked.skip > 0 then skipped asked t else t in
  let projected t = if project then projected asked t else t in
  let limited t = match asked.limit with Some n -> limited n t | None -> t in
  planned_apart asked
    (if is_sorted asked plan then limited (projected (if asked.skip > 0 then skip_first asked input else input))
     else if Plan.sorts_entries plan then
       (* those that are given are fetched, or as many as it takes until there are enough *)
       if input.filter = nothing then projected (before_fetch input (fun found -> skip (sorted asked ~simple:false ~given found)))
       else
         let given = given + asked.skip and all found = { (sorted { asked with skip = 0; limit = None } ~simple:false ~given found) with given = input.documents } in
         limited (projected (skip { (before_fetch input all) with given }))
     else if asked.limit = None && project && keeps_order asked then skip (sorted asked ?simple ~given:(max given input.given) (projected input))
     else projected (skip (sorted asked ?simple ~given input)))

(* ---- commands ---------------------------------------------------------------------------------------------------- *)

let is_never asked (plan : plan) =
  match plan.scans with [ { source = Records; runs = [ { ranges = []; _ } ]; _ } ] -> Parsed.is_never (conditions asked) | _ -> false

(* a computed field needs the whole document, which MongoDB looks up by its [_id] in yet another way *)
let id_hack asked read =
  stage "IDHACK" [ ("nss", Bson.String asked.ns) ] ~given:read.matched ~keys:(all_entries read) ~documents:read.looked_at ~uses:(Key.id.name, Key.id.keys)
    ~counts:[ ("keysExamined", number (all_entries read)); ("docsExamined", number read.looked_at) ]

let find ?work asked = function
  | None -> absent
  | Some plan when is_never asked plan -> eof "predicateEvalsToFalse"
  | Some plan -> (
    let read = read_of plan work and given = given_of work in
    match on_express asked plan with
    | Some spec when plain_fields asked.fields ->
      let fields = if asked.fields = nothing then [] else [ ("projection", asked.fields); ("projectionCovered", Bson.Bool false) ] in
      express (if is_clustered asked then "EXPRESS_CLUSTERED_IXSCAN" else "EXPRESS_IXSCAN") asked spec ~fields ~counts:[] ~given read
    | Some spec when is_id spec && not (is_clustered asked) -> projected asked (id_hack asked read)
    | _ -> ordered asked plan ~given (scanned asked plan work read))

let one_range (plan : plan) = match plan.scans with [ { runs = [ { ranges = [ _ ]; _ } ]; _ } ] -> true | _ -> false

(* only the entries are counted, and not even those if it is about all of them *)
let count_scan asked (index : Plan.about) bounds ~read ~given =
  let ends = Index_bounds.ends bounds in
  let key end_of = Bson.Document (List.map (fun ((field, _, _) as ends) -> (field, fst (end_of ends))) ends) in
  let included end_of = Bson.Bool (List.for_all (fun ends -> snd (end_of ends)) ends) in
  let from (_, from, _) = from and upto (_, _, upto) = upto in
  stage "COUNT_SCAN" ~first:[ ("keysExamined", number read) ] ~given ~keys:read ~uses:(index.spec.name, index.spec.keys)
    (("nss", Bson.String asked.ns) :: described index
    @ [ ("indexBounds", Document [ ("startKey", key from); ("startKeyInclusive", included from); ("endKey", key upto); ("endKeyInclusive", included upto) ]) ])

let count ?work asked plan =
  let given = given_of work and skipped = number asked.skip in
  let counts = [ ("nCounted", number given); ("nSkipped", skipped) ] in
  let counted input = { (above "COUNT" [] input ~counts ~given:0) with steps = input.given } in
  match plan with
  | None -> counted absent
  | Some _ when asked.selector = nothing && asked.hint = None -> stage "RECORD_STORE_FAST_COUNT" [] ~counts ~given:0
  | Some plan when is_never asked plan -> counted (eof "predicateEvalsToFalse")
  | Some plan -> (
    let read = read_of plan work in
    (* how many the entries alone have found is not known of the documents, for there were none *)
    let is_from_entries = read.looked_at = 0 && Option.is_none (columns_of plan) in
    let found = if is_from_entries then { read with matched = given + asked.skip; looked_at = given + asked.skip } else read in
    match on_express { asked with fields = nothing } plan with
    | Some spec when is_id spec && not (is_clustered asked) -> counted (id_hack asked read)
    | _ -> (
      match (scanned asked plan work found, plan.scans) with
      | { stage = "FETCH"; filter; inputs = [ { stage = "IXSCAN"; filter = of_id; _ } ]; _ }, [ scan ]
        when filter = nothing && of_id = nothing && read.looked_at = 0 && one_range plan && (is_multikey (index_of asked scan) || not (has_several (index_of asked scan))) ->
        let index = index_of asked scan in
        let bounds = Index_bounds.(of_scan (places index.spec (matcher asked)) index.spec scan) in
        counted (count_scan asked index bounds ~read:(all_entries read) ~given:(given + asked.skip))
      | { stage = "FETCH"; filter; inputs = [ found ]; _ }, _ when filter = nothing && read.looked_at = 0 -> counted (planned_apart asked found)
      | input, _ -> counted (planned_apart asked input)))

let change ?work ?(returns = false) asked change plan =
  let given = given_of work in
  let out = if returns then min 1 given else 0 in
  let modify, upsert, delete =
    match change with Update { upsert } -> (number given, number (if upsert && given = 0 then 1 else 0), number 0) | Delete _ -> (number 0, number 0, number given)
  in
  let several = match change with Update _ -> asked.limit = None | Delete { multi } -> multi in
  match plan with
  | None -> absent
  | Some plan -> (
    let read = read_of plan work in
    let input () =
      let scanned = scanned asked plan work read in
      if several || asked.sort <> nothing then ordered { asked with fields = nothing } ~simple:false plan ~given scanned
      else planned_apart asked (if given > 0 then left scanned else scanned)
    in
    match (on_express { asked with fields = nothing } plan, change) with
    | Some spec, _ when is_id spec && change <> Update { upsert = true } ->
      express (match change with Update _ -> "EXPRESS_UPDATE" | Delete _ -> "EXPRESS_DELETE") asked spec ~fields:[] ~given:out read
        ~counts:[ ("nWouldModify", modify); ("nWouldUpsert", upsert); ("nWouldDelete", delete) ]
    | on_id, Update _ ->
      let input = if Option.fold ~none:false ~some:is_id on_id && not (is_clustered asked) then id_hack asked read else input () in
      let t = above "UPDATE" [] input ~given:out ~counts:[ ("nMatched", number given); ("nWouldModify", modify); ("nWouldUpsert", upsert) ] in
      if returns && asked.fields <> nothing then projected ~simple:false asked t else t
    | _, Delete { multi } ->
      let t = above (if multi then "BATCHED_DELETE" else "DELETE") [] (input ()) ~given:out ~counts:[ ("nWouldDelete", delete) ] in
      if returns && asked.fields <> nothing then projected ~simple:false asked t else t)

(* ---- as it is shown ---------------------------------------------------------------------------------------------------- *)

let inputs shown t =
  match t.inputs with
  | [] -> []
  | [ one ] when not (List.mem t.stage [ "OR"; "SORT_MERGE"; "GEO_NEAR_2D"; "GEO_NEAR_2DSPHERE" ]) -> [ ("inputStage", Bson.Document (shown one)) ]
  | several -> [ ("inputStages", Bson.Array (List.map (fun one -> Bson.Document (shown one)) several)) ]

let named_stage t = ("stage", Bson.String t.stage) :: if t.filter = nothing then [] else [ ("filter", t.filter) ]

let rec shown t = named_stage t @ t.about @ inputs shown t

let rec worked ~named t =
  let n = number in
  let steps =
    if t.express then []
    else
      [ ("nReturned", n t.given); ("executionTimeMillisEstimate", n 0); ("works", n (t.steps + 1)); ("advanced", n t.given); ("needTime", n (max 0 (t.steps - t.given)));
        ("needYield", n 0); ("saveState", n 0); ("restoreState", n 0); ("isEOF", n (if t.ended then 1 else 0)) ]
  in
  let about = if named then t.about else List.remove_assoc "nss" t.about in
  named_stage t @ steps @ t.first @ about @ t.counts @ inputs (worked ~named) t

let top fields = Bson.Document (("isCached", Bson.Bool false) :: fields)
let planned t = top (shown t)
let executed ?(named = true) t = top (worked ~named t)
let rec fold f acc t = List.fold_left (fold f) (f acc t) t.inputs
let name t = t.stage
let given (t : t) = t.given
let keys t = fold (fun n (t : t) -> n + t.keys) 0 t
let documents t = fold (fun n (t : t) -> n + t.documents) 0 t

let examined t effort =
  let shown =
    match Effort.looks effort with
    | { plan = { text = Some { others = Some (_, plan); _ }; _ }; _ } as first :: _ as looks -> first :: Option.to_list (look_of plan looks)
    | looks -> List.of_seq (Seq.take 1 (List.to_seq looks))
  in
  let others of_ all = List.fold_left (fun n look -> n - of_ look) all shown in
  (keys t + others Effort.keys_of (Effort.keys effort), documents t + others (fun look -> look.documents) (Effort.documents effort))

let sorts t = fold (fun sorts t -> sorts || t.stage = "SORT") false t

let rec scans_of t =
  match (t.uses, t.inputs) with
  | _ when t.stage = "IDHACK" || t.stage = "EXPRESS_CLUSTERED_IXSCAN" -> [ t.stage ]
  | Some (_, keys), _ when t.stage = "EXPRESS_UPDATE" || t.stage = "EXPRESS_DELETE" -> [ Printf.sprintf "EXPRESS_IXSCAN %s,%s" (Message.value keys) t.stage ]
  | Some (_, keys), _ -> [ t.stage ^ " " ^ Message.value keys ]
  | None, [] -> [ t.stage ]
  | None, inputs -> List.concat_map scans_of inputs

let summary t = String.concat ", " (scans_of t)
