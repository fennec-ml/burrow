open Burrow
open Query

type asked = {
  ns : string;
  kind : Kind.t;
  selector : Bson.t;
  sort : Bson.t;
  skip : int;
  limit : int option;
  fields : Bson.t;
  hint : string option;
  min : Bson.t option;
  max : Bson.t option;
}

type plan = Plan.facts Plan.t
type work = { look : Effort.look option; given : int }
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
let eof why = stage "EOF" [ ("type", Bson.String why) ] ~given:0
let absent = eof "nonExistentNamespace"

(* ---- the scans ------------------------------------------------------------------------------------------- *)

let direction backwards = ("direction", Bson.String (if backwards then "backward" else "forward"))

let is_id (spec : Key.spec) = Bson.equal spec.keys Key.id.keys

let described (spec : Key.spec) ~multikey =
  let array (f : Key.field) = (f.name, Bson.Array (if multikey then [ String f.path.name ] else [])) in
  [ ("keyPattern", spec.keys); ("indexName", Bson.String spec.name); ("isMultiKey", Bson.Bool multikey) ]
  @ (if is_id spec || spec.kind = Hashed then [] else [ ("multiKeyPaths", Bson.Document (List.map array spec.fields)) ])
  @ [ ("isUnique", Bson.Bool (Key.is_unique spec)); ("isSparse", Bool spec.sparse); ("isPartial", Bool (spec.partial <> None)); ("indexVersion", Int 2) ]

(* MongoDB shows no bounds of a scan between two keys that were given *)
let has_keys asked = asked.min <> None || asked.max <> None
let bounds asked spec selector scan = if has_keys asked then Bounds.none else Bounds.of_scan spec selector scan

(* a document that has several entries is given once *)
let index_scan asked (facts : Plan.facts) bounds ~backwards ~read ~given =
  let spec = facts.spec in
  let counts =
    [ ("keysExamined", number read); ("seeks", number 1); ("dupsTested", number (if facts.multikey then read else 0)); ("dupsDropped", number (read - given));
      ("peakTrackedMemBytes", number 0) ]
  in
  stage "IXSCAN" ~counts ~steps:read ~given ~keys:read ~uses:(spec.name, spec.keys)
    ((("nss", Bson.String asked.ns) :: described spec ~multikey:facts.multikey) @ [ direction backwards; ("indexBounds", Bounds.shown bounds) ])

(* Whether the entries of an index say all that a condition asks, so that nobody has to look at the document for it. *)
let said (facts : Plan.facts) bounds (condition : Bson.t) =
  match condition with
  | Document [ (field, _) ] when Bounds.narrows bounds field ->
    let spec = Key.spec ~name:field (Bson.doc [ (field, Int 1) ]) and matcher = Matcher.compile condition in
    let alone : _ Plan.collection =
      { indexes = [ spec ]; facts = (fun spec -> { spec; multikey = false; cut = false }); long_ids = false; by_id = false; by_insertion = false;
        count = (fun _ ~most -> most) }
    in
    let plan = Plan.choose alone matcher Sorter.none ~wanted:max_int in
    (* of an array each entry is another element, and only one of the conditions is met by those that are read *)
    let is_the_one () = List.for_all (fun scan -> Bounds.same field (Bounds.of_scan spec matcher scan) bounds) plan.scans in
    plan.exact && ((not facts.multikey) || is_the_one ())
  | _ -> false

let rest_of asked (plan : plan) (facts : Plan.facts) bounds =
  if plan.exact && not (has_keys asked) then nothing else Parsed.together (List.filter (fun c -> not (said facts bounds c)) (Parsed.conditions asked.selector))

type read = { entries : int array; looked_at : int; matched : int }

let read_of (plan : plan) work =
  match Option.bind work (fun work -> work.look) with
  | Some look -> { entries = look.Effort.passed; looked_at = look.documents; matched = look.matched }
  | None -> { entries = Array.make (List.length plan.scans) 0; looked_at = 0; matched = 0 }

let fetched asked ?(filter = nothing) read input =
  let documents = read.looked_at in
  stage "FETCH" ~filter ~given:read.matched ~steps:documents ~documents ~inputs:[ input ]
    ~counts:[ ("docsExamined", number documents); ("alreadyHasObj", number 0) ]
    [ ("nss", Bson.String asked.ns) ]

let whole_collection asked ?(clustered = false) ~filter ~backwards ~bounds read =
  let documents = max read.looked_at read.matched in
  stage (if clustered then "CLUSTERED_IXSCAN" else "COLLSCAN") ~filter ~given:read.matched ~steps:documents ~documents
    ~counts:[ ("docsExamined", number documents) ]
    ([ ("nss", Bson.String asked.ns); direction backwards ] @ bounds)

(* The documents lie in the order of their [_id]: reading them so is what MongoDB does with the index that it has on it. *)
let id_index asked = { Plan.spec = (match asked.kind with Clustered { name; _ } -> Key.spec ~name Key.id.keys | _ -> Key.id); multikey = false; cut = false }

let by_id asked (plan : plan) = asked.hint = Some Key.id.name || match asked.sort with Bson.Document (("_id", _) :: _) -> plan.sorted | _ -> false
let is_clustered asked = match asked.kind with Clustered _ -> true | _ -> false

(* from and to which [_id], with an end that is open as the largest or smallest number *)
let records bounds =
  let numeric : Bson.t -> Bson.t = function Min_key -> Float neg_infinity | Max_key -> Float infinity | v -> v in
  match Bounds.ends bounds with
  | [ (_, (from, _), (upto, _)) ] ->
    let low, high = if Bson.compare from upto <= 0 then (from, upto) else (upto, from) in
    [ ("minRecord", numeric low); ("maxRecord", numeric high) ]
  | _ -> []

let of_records asked (plan : plan) (scan : _ Plan.scan) read =
  let facts = id_index asked and backwards = scan.backwards in
  let bounds = bounds asked facts.spec (Matcher.compile asked.selector) scan in
  let selected = Parsed.selector asked.selector in
  if is_clustered asked then
    if Plan.is_everything scan then whole_collection asked ~filter:selected ~backwards ~bounds:[] read
    else whole_collection asked ~clustered:true ~filter:(if plan.exact then nothing else selected) ~backwards ~bounds:(records bounds) read
  else if Plan.is_everything scan && not (by_id asked plan) then whole_collection asked ~filter:selected ~backwards ~bounds:[] read
  else
    fetched asked ~filter:(rest_of asked plan facts bounds) read (index_scan asked facts bounds ~backwards ~read:read.entries.(0) ~given:read.entries.(0))

let is_or = function Bson.Document [ ("$or", _) ] -> true | _ -> false
let either_way input = above "SUBPLAN" [] input ~given:input.given

let scanned asked (plan : plan) read =
  let selector = Matcher.compile asked.selector in
  let of_index i (scan : _ Plan.scan) =
    let facts = match scan.source with Entries facts -> facts | Records -> id_index asked in
    let bounds = bounds asked facts.spec selector scan and entries = read.entries.(i) in
    let given = if facts.multikey && List.length plan.scans = 1 then min entries read.looked_at else entries in
    (facts, bounds, index_scan asked facts bounds ~backwards:scan.backwards ~read:entries ~given)
  in
  match plan.scans with
  | [ ({ source = Records; _ } as scan) ] ->
    let t = of_records asked plan scan read in
    if t.stage = "COLLSCAN" && is_or t.filter then either_way t else t
  | [ scan ] ->
    let facts, bounds, input = of_index 0 scan in
    fetched asked ~filter:(rest_of asked plan facts bounds) read input
  | scans ->
    let inputs = List.mapi (fun i scan -> let _, _, input = of_index i scan in input) scans in
    let together = List.fold_left (fun n input -> n + input.given) 0 inputs in
    let either = stage "OR" [] ~given:read.looked_at ~steps:together ~counts:[ ("dupsTested", number together); ("dupsDropped", number (together - read.looked_at)) ] ~inputs in
    (match Parsed.conditions asked.selector with
     | [ _ ] -> either_way (fetched asked read either)
     | several -> fetched asked ~filter:(Parsed.together (List.filter (fun c -> not (is_or c)) several)) read either)

(* ---- the express way --------------------------------------------------------------------------------------- *)

let plain_fields fields = List.for_all (fun (name, v) -> (not (String.contains name '.')) && match v with Bson.Bool _ | Int _ | Int64 _ | Float _ -> true | _ -> false) (Bson.fields fields)

(* one value of a field, which is one entry of an index at most *)
let one_value asked =
  match Parsed.conditions asked.selector with
  | [ Document [ (_, Document [ ("$eq", (Null | Array _ | Regex _)) ]) ] ] -> None
  | [ Document [ (field, Document [ ("$eq", _) ]) ] ] when asked.skip = 0 && asked.hint = None -> Some field
  | _ -> None

let on_express asked (plan : plan) =
  match (one_value asked, plan.scans) with
  | Some "_id", [ { source = Records; runs = [ { ranges = [ r ]; _ } ]; _ } ] when Plan.is_point r -> Some (id_index asked).spec
  | Some field, [ { source = Entries { spec = { fields = [ f ]; kind = Ordered; _ } as spec; _ }; runs = [ { ranges = [ _ ]; _ } ]; _ } ]
    when String.equal f.name field && (field = "_id" || (asked.sort = nothing && (spec.unique || asked.limit = Some 1))) -> Some spec
  | _ -> None

let named (spec : Key.spec) = [ ("keyPattern", Bson.String (Shown.value spec.keys)); ("indexName", Bson.String spec.name) ]

let express name asked (spec : Key.spec) ~fields ~counts ~given read =
  let keys = if is_clustered asked then 0 else read.entries.(0) in
  let documents = read.looked_at in
  let counted = [ ("keysExamined", number keys); ("docsExamined", number documents); ("nReturned", number given) ] in
  stage name ~express:true ~counts:(counted @ counts) ~given ~keys ~documents ~uses:(spec.name, spec.keys) ((if is_clustered asked then [] else named spec) @ fields)

(* ---- the order, and which of them ----------------------------------------------------------------------------- *)

let sorted asked ~given ?(simple = true) input =
  let most = Option.map (fun limit -> asked.skip + limit) asked.limit in
  let about =
    [ ("sortPattern", asked.sort); ("memLimit", number (100 * 1024 * 1024)) ]
    @ (match most with Some n -> [ ("limitAmount", number n) ] | None -> [])
    @ [ ("type", Bson.String (if simple then "simple" else "default")) ]
  in
  let none = List.map (fun name -> (name, number 0)) [ "spills"; "spilledRecords"; "spilledBytes"; "spilledDataStorageSize"; "peakTrackedMemBytes" ] in
  above "SORT" about input ~given:(match most with Some n -> min n input.given | None -> max given input.given)
    ~counts:([ ("totalDataSizeSorted", number 0); ("usedDisk", Bson.Bool false) ] @ none)

let projected ?(simple = true) asked input =
  let name = if simple && plain_fields asked.fields then "PROJECTION_SIMPLE" else "PROJECTION_DEFAULT" in
  above name [ ("transformBy", asked.fields) ] input ~given:input.given

(* whether the fields that sort are still there when the others are left out *)
let keeps_order asked =
  let projection = Projection.compile asked.fields in
  plain_fields asked.fields && List.for_all (fun (name, _) -> Projection.keeps projection (Path.top name)) (Bson.fields asked.sort)

let skipped asked input = above "SKIP" [ ("skipAmount", number asked.skip) ] input ~given:(max 0 (input.given - asked.skip))

(* nobody asks for more once there are enough, so those below do not know whether they have come to their end *)
let rec left t = { t with ended = false; inputs = List.map left t.inputs }
let enough input = { input with inputs = List.map left input.inputs }
let limited n input = let t = above "LIMIT" [ ("limitAmount", number n) ] input ~given:(min n input.given) in if input.given >= n then enough t else t

let is_sorted asked (plan : plan) = plan.sorted || asked.sort = nothing || Hint.is_natural asked.sort

(* no document is fetched to be passed over *)
let skip_first asked t =
  match t with
  | { stage = "FETCH"; inputs = [ ({ stage = "IXSCAN"; _ } as scan) ]; filter; _ } when filter = nothing ->
    let scan = skipped asked scan in
    { t with given = scan.given; steps = scan.given; inputs = [ scan ] }
  | _ -> skipped asked t

let ordered asked ?simple (plan : plan) ~given input =
  let project = asked.fields <> nothing and skip t = if asked.skip > 0 then skipped asked t else t in
  let projected t = if project then projected asked t else t in
  if is_sorted asked plan then
    let t = projected (if asked.skip > 0 then skip_first asked input else input) in
    match asked.limit with Some n -> limited n t | None -> t
  else if asked.skip = 0 && asked.limit = None && project && keeps_order asked then sorted asked ?simple ~given (projected input)
  else projected (skip (sorted asked ?simple ~given input))

(* ---- commands ---------------------------------------------------------------------------------------------------- *)

let is_never asked = Parsed.conditions asked.selector = [ Bson.doc [ ("$alwaysFalse", Int 1) ] ]
let given_of work = Option.fold ~none:0 ~some:(fun (work : work) -> work.given) work

(* a computed field needs the whole document, which MongoDB looks up by its [_id] in yet another way *)
let id_hack asked read =
  stage "IDHACK" [ ("nss", Bson.String asked.ns) ] ~given:read.matched ~keys:read.entries.(0) ~documents:read.looked_at ~uses:(Key.id.name, Key.id.keys)
    ~counts:[ ("keysExamined", number read.entries.(0)); ("docsExamined", number read.looked_at) ]

let find ?work asked = function
  | None -> absent
  | Some _ when is_never asked -> eof "predicateEvalsToFalse"
  | Some plan -> (
    let read = read_of plan work and given = given_of work in
    match on_express asked plan with
    | Some spec when plain_fields asked.fields ->
      let fields = if asked.fields = nothing then [] else [ ("projection", asked.fields); ("projectionCovered", Bson.Bool false) ] in
      express (if is_clustered asked then "EXPRESS_CLUSTERED_IXSCAN" else "EXPRESS_IXSCAN") asked spec ~fields ~counts:[] ~given read
    | Some spec when is_id spec && not (is_clustered asked) -> projected asked (id_hack asked read)
    | _ -> ordered asked plan ~given (scanned asked plan read))

let one_range (plan : plan) = match plan.scans with [ { runs = [ { ranges = [ _ ]; _ } ]; _ } ] -> true | _ -> false

(* only the entries are counted, and not even those if it is about all of them *)
let count_scan asked (facts : Plan.facts) bounds ~read ~given =
  let ends = Bounds.ends bounds in
  let key end_of = Bson.Document (List.map (fun ((field, _, _) as ends) -> (field, fst (end_of ends))) ends) in
  let included end_of = Bson.Bool (List.for_all (fun ends -> snd (end_of ends)) ends) in
  let from (_, from, _) = from and upto (_, _, upto) = upto in
  stage "COUNT_SCAN" ~first:[ ("keysExamined", number read) ] ~given ~keys:read ~uses:(facts.spec.name, facts.spec.keys)
    ((("nss", Bson.String asked.ns) :: described facts.spec ~multikey:facts.multikey)
    @ [ ("indexBounds", Document [ ("startKey", key from); ("startKeyInclusive", included from); ("endKey", key upto); ("endKeyInclusive", included upto) ]) ])

let count ?work asked plan =
  let given = given_of work and skipped = number asked.skip in
  let counts = [ ("nCounted", number given); ("nSkipped", skipped) ] in
  let counted input = { (above "COUNT" [] input ~counts ~given:0) with steps = input.given } in
  match plan with
  | None -> counted absent
  | Some _ when asked.selector = nothing && asked.hint = None -> stage "RECORD_STORE_FAST_COUNT" [] ~counts ~given:0
  | Some _ when is_never asked -> counted (eof "predicateEvalsToFalse")
  | Some plan -> (
    let read = read_of plan work in
    match on_express { asked with fields = nothing } plan with
    | Some spec when is_id spec && not (is_clustered asked) -> counted (id_hack asked read)
    | _ -> (
      match scanned asked plan read with
      | { stage = "FETCH"; filter; inputs = [ ({ stage = "IXSCAN"; _ } as scan) ]; _ } when filter = nothing && read.looked_at = 0 ->
        let scanned = List.hd plan.scans in
        let facts = match scanned.source with Entries facts -> facts | Records -> id_index asked in
        let bounds = Bounds.of_scan facts.spec (Matcher.compile asked.selector) scanned in
        counted (if one_range plan then count_scan asked facts bounds ~read:read.entries.(0) ~given:(given + asked.skip) else scan)
      | input -> counted input))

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
      let scanned = scanned asked plan read in
      if several || asked.sort <> nothing then ordered { asked with fields = nothing } ~simple:false plan ~given scanned else if given > 0 then left scanned else scanned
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
  | [ one ] when t.stage <> "OR" -> [ ("inputStage", Bson.Document (shown one)) ]
  | several -> [ ("inputStages", Bson.Array (List.map (fun one -> Bson.Document (shown one)) several)) ]

let named_stage t = ("stage", Bson.String t.stage) :: if t.filter = nothing then [] else [ ("filter", t.filter) ]

let rec shown t = named_stage t @ t.about @ inputs shown t

let rec worked t =
  let n = number in
  let steps =
    if t.express then []
    else
      [ ("nReturned", n t.given); ("executionTimeMillisEstimate", n 0); ("works", n (t.steps + 1)); ("advanced", n t.given); ("needTime", n (max 0 (t.steps - t.given)));
        ("needYield", n 0); ("saveState", n 0); ("restoreState", n 0); ("isEOF", n (if t.ended then 1 else 0)) ]
  in
  named_stage t @ steps @ t.first @ t.about @ t.counts @ inputs worked t

let top fields = Bson.Document (("isCached", Bson.Bool false) :: fields)
let planned t = top (shown t)
let executed t = top (worked t)
let rec fold f acc t = List.fold_left (fold f) (f acc t) t.inputs
let name t = t.stage
let given (t : t) = t.given
let keys t = fold (fun n (t : t) -> n + t.keys) 0 t
let documents t = fold (fun n (t : t) -> n + t.documents) 0 t
let sorts t = fold (fun sorts t -> sorts || t.stage = "SORT") false t
let indexes t = List.sort_uniq String.compare (fold (fun names t -> match t.uses with Some (name, _) -> name :: names | None -> names) [] t)
let express t = t.express

let summary t =
  let scan (t : t) =
    match (t.inputs, t.uses) with
    | [], _ when t.stage = "IDHACK" || t.stage = "EXPRESS_CLUSTERED_IXSCAN" -> [ t.stage ]
    | [], Some (_, keys) -> [ t.stage ^ " " ^ Shown.value keys ]
    | [], None -> [ t.stage ]
    | _ -> []
  in
  String.concat ", " (List.rev (fold (fun scans t -> scan t @ scans) [] t))
