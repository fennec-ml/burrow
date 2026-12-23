open Query

let on_scan : (string -> selector:Bson.t -> unit) ref = ref (fun _ ~selector:_ -> ())

(* ---- what a plan leads to ------------------------------------------------------------------------ *)

type plan = Catalog.index Plan.t

let one_id : _ Plan.scan -> _ = function { source = Records; points = true; runs = [ { ranges = [ { lo; _ } ]; _ } ]; _ } -> Some lo | _ -> None

let table records (s : Catalog.index Plan.scan) = match s.source with Records -> records | Entries i -> i.table

(* a plan that is followed, and who wants to know what that takes *)
type way = { plan : plan; look : Effort.look option }

let matched { look; _ } n = Option.iter (fun look -> Effort.match_ look n) look

let open_ txn records ?at_once { plan; look } =
  let run (s : _ Plan.scan) (r : Plan.run) : Scan.run =
    let index = match s.source with Records -> false | Entries _ -> true in
    (* in the range of an id there is room for one key *)
    let only (r : Plan.range) = { r with hi = Some (r.lo ^ "\000") } in
    { table = table records s; index; prefix = r.prefix; ranges = (if s.points && not index then List.map only r.ranges else r.ranges); values = s.values }
  in
  let part scans : Scan.part =
    { backwards = List.exists (fun (s : _ Plan.scan) -> s.backwards) scans; runs = List.concat_map (fun (s : _ Plan.scan) -> List.map (run s) s.runs) scans }
  in
  let once = match plan.scans with [ s ] -> s.once | _ -> true in
  let whole = if plan.exact then max_int else Index.whole (Entries ()) in
  let ending = Option.map Effort.read look in
  Store.scan txn ~records ~how:{ once; each = 0; whole } ?at_once ?ending (if plan.merged then [ part plan.scans ] else List.map (fun s -> part [ s ]) plan.scans)

(* what C is not sure about; a document can take long, so others go on after each *)
let matches w selector =
  let only = Matcher.fields selector in
  fun (raw : Raw.t) -> raw.sure || begin Catalog.keep_pace w; Matcher.matches selector (Raw.decode ?only raw) end

let test selector (plan : plan) = if plan.exact then None else Some (Matcher.test selector)
let at_once = 256

(* The documents that match, [limit] of them but for the first [skip], in batches. *)
let matching (w : _ Catalog.work) records selector ?(skip = 0) ?(limit = max_int) ({ plan; look } as way) : Raw.t list Seq.t =
  let matches = matches w selector and test = test selector plan in
  match plan.scans with
  | [ s ] when one_id s <> None ->
    let found = Option.to_list (Option.bind (one_id s) (Store.find w.txn records)) in
    Option.iter (Effort.by_key ~found:(List.length found)) look;
    let found = List.filter (fun raw -> plan.exact || matches { raw with sure = false }) found in
    matched way (List.length found);
    if skip = 0 && found <> [] then Seq.return found else Seq.empty
  | _ ->
    let rec go ((scan, close) as s) skip limit () =
      Catalog.keep_pace w;
      if limit = 0 || Scan.at_end scan then (close (); Seq.Nil)
      else if skip > 0 && plan.exact then begin
        let passed = Scan.skip scan ~most:skip in
        matched way passed;
        go s (skip - passed) limit ()
      end
      else
        let batch = Scan.next scan test ~most:(if limit > at_once - skip then at_once else skip + limit) in
        let batch = if plan.exact then batch else List.filter matches batch in
        matched way (List.length batch);
        match drop skip batch with
        | [], skip -> go s skip limit ()
        | batch, _ -> Seq.Cons (batch, go s 0 (limit - List.length batch))
    and drop skip = function _ :: rest when skip > 0 -> drop (skip - 1) rest | batch -> (batch, skip) in
    fun () -> go (open_ w.txn records way ~at_once:(if limit > at_once - skip then at_once else skip + limit)) skip limit ()

(* The first of them, if they are among so many documents. *)
let soon (w : _ Catalog.work) records selector ~skip ~limit ~most way =
  let matches = matches w selector and test = test selector way.plan and wanted = skip + limit in
  let scan, close = open_ w.txn records way ~at_once:(min at_once wanted) in
  let rec go left found =
    Catalog.keep_pace w;
    if left = 0 || Scan.at_end scan then Some (List.of_seq (Seq.drop skip (List.to_seq (List.concat (List.rev found)))))
    else if Scan.documents scan > most then None
    else
      let batch = List.filter matches (Scan.next scan test ~most:left) in
      matched way (List.length batch);
      go (left - List.length batch) (batch :: found)
  in
  let found = go wanted [] in
  close ();
  found

(* the same, in another order *)
let sorted (w : _ Catalog.work) records selector order ~skip ~limit way : Raw.t list Seq.t =
 fun () ->
  let matches = matches w selector and test = test selector way.plan in
  let only = List.map (fun (name, _) -> Path.top name) (Sorter.fields order) in
  let encoded (v, down) = let e = Key_codec.encode v in if down then Key_codec.complement e else e in
  let key raw = String.concat "" (List.map encoded (Sorter.keys order (Raw.decode ~only raw))) in
  let scan, close_scan = open_ w.txn records way in
  let sort = Sort.create ~skip ~limit in
  let close = Store.hold w.txn (fun () -> Sort.close sort) in
  while not (Scan.at_end scan) do
    Catalog.keep_pace w;
    List.iter (fun raw -> if matches raw then Sort.add sort raw ~key:(key raw)) (Sort.take sort scan test order)
  done;
  close_scan ();
  matched way (Sort.taken sort);
  let rec go () =
    if Sort.at_end sort then (close (); Seq.Nil) else match Sort.next sort ~most:at_once with [] -> go () | batch -> Seq.Cons (batch, go)
  in
  go ()

(* of many ranges only some are looked at *)
let estimate txn records scan =
  let ranges = List.concat_map (fun (r : Plan.run) -> r.ranges) (Index.fit scan).runs and table = table records scan in
  let count = List.fold_left (fun n range -> n + Store.estimate txn table range) 0 in
  let all = List.length ranges and most = 16 in
  if all <= most then count ranges
  else
    let some = List.filteri (fun i _ -> i mod (all / most) = 0) ranges in
    count some * all / List.length some

let about (i : Catalog.index) : Plan.about = { spec = i.spec; arrays = i.arrays; cut = i.cut }

let choice (w : _ Catalog.work) (c : Catalog.collection) records : _ Plan.collection =
  let by_id = Place.by_id w c in
  { indexes = List.filter (Catalog.usable w) c.indexes;
    about;
    by_id;
    long_ids = c.long_ids;
    ties_by_id = by_id;
    as_inserted = false;
    documents = Store.entries w.txn records;
    estimate = estimate w.txn records;
    costs = { lying = 5; fetched = 15; placed = 0; sorted = 60 } }

(* what of it lies in this range as well *)
let rec within (range : _ Plan.scan -> Plan.range) (plan : plan) =
  let scan s =
    let { Plan.lo; hi } = range s in
    let both (r : Plan.range) : Plan.range option =
      let lo = max r.lo lo and hi = match (r.hi, hi) with Some a, Some b -> Some (min a b) | None, one | one, None -> one in
      match hi with Some hi when String.compare hi lo <= 0 -> None | _ -> Some { lo; hi }
    in
    { s with Plan.runs = List.map (fun (r : Plan.run) -> { r with ranges = List.filter_map both r.ranges }) s.runs }
  in
  { plan with scans = List.map scan plan.scans; instead = Option.map (fun (enough, other) -> (enough, within range other)) plan.instead }

(* ---- an index that somebody insists on *)

let whole_index i order : plan =
  let run = { Plan.prefix = 0; ranges = [ Plan.everything ] } in
  { scans = [ { source = Entries i; runs = [ run ]; points = false; values = []; backwards = false; once = List.exists (( <> ) 0) i.arrays } ];
    merged = false; sorted = Sorter.fields order = []; loose = false; exact = false; whole = true; instead = None }

let from_key_to_key (spec : Key.spec) ~longest ~min ~max : Plan.range =
  let key v =
    if spec.kind <> Ordered || List.map fst (Bson.fields v) <> List.map (fun (f : Key.field) -> f.name) spec.fields then
      Refused.refuse 51174 "The index chosen is not compatible with min/max";
    let key = Key.key spec (List.map snd (Bson.fields v)) in
    if String.length key > longest then Refused.refuse 72 "min and max can have no more than %d bytes in Burrow" longest;
    key
  in
  let lo = Option.fold ~none:"" ~some:key min and hi = Option.map key max in
  if Option.fold ~none:false ~some:(fun hi -> String.compare hi lo <= 0) hi then
    Refused.refuse 51175 "The value provided for min() does not come before the value provided for max() in the hinted index";
  { lo; hi }

(* any way through it is better than one without *)
let insisted w (c : Catalog.collection) ({ index; min; max; _ } : Catalog.hint) (all : _ Plan.collection) selector order ~reading ~wanted =
  let id_index = match Catalog.kind w c with Clustered { name; _ } -> name | _ -> Key.id.name in
  let indexes = List.filter (fun (i : Catalog.index) -> String.equal i.spec.name index) all.indexes in
  let by_id = all.by_id && String.equal index id_index in
  if indexes = [] && not by_id then Refused.refuse 2 "hint provided does not correspond to an existing index";
  if Sorter.natural order then Refused.refuse 2 "index hint not allowed with $natural sort order";
  let estimate (scan : _ Plan.scan) = match scan.source with Records when indexes <> [] -> 1 lsl 40 | _ -> all.estimate scan in
  let plan = Index.fitting (Plan.choose { all with indexes; by_id; documents = 0; estimate } selector order ~reading ~wanted) in
  let plan = match (indexes, plan.scans) with [ i ], [ { source = Records; runs = _ :: _; _ } ] -> whole_index i order | _ -> plan in
  if min = None && max = None then plan
  else
    let spec, longest = match indexes with i :: _ -> (i.spec, Index.whole (Entries ())) | [] -> (Key.id, Index.whole Records) in
    let range = from_key_to_key spec ~longest ~min ~max in
    { (within (fun _ -> range) plan) with whole = false }

let plan (w : _ Catalog.work) (c : Catalog.collection) records selector order ~reading ~wanted =
  let all = choice w c records in
  match w.hint with
  | Some hint when String.equal hint.on c.name -> insisted w c hint all selector order ~reading ~wanted
  | _ -> Index.fitting (Plan.choose all selector order ~reading ~wanted)

let shown (plan : plan) : Plan.about Plan.t =
  let scan (s : _ Plan.scan) = { s with source = (match s.source with Records -> Plan.Records | Entries i -> Entries (about i)) } in
  { plan with scans = List.map scan plan.scans; instead = None }

let way (w : _ Catalog.work) (c : Catalog.collection) plan = { plan; look = Option.map (fun effort -> Effort.look effort c.name (shown plan)) w.effort }

let chosen w (c : Catalog.collection) records selector order ~reading ~wanted =
  let plan = plan w c records selector order ~reading ~wanted in
  if plan.whole then !on_scan c.name ~selector:(Matcher.source selector);
  way w c plan

(* ---- queries ------------------------------------------------------------------------------------------ *)

let limited_to most batches =
  match most with
  | None -> batches
  | Some most ->
    let n = ref 0 in
    Seq.map (fun batch -> n := !n + List.length batch; if !n > most then Refused.refuse 292 "more than %d documents for one query" most; batch) batches

let planned w c records (q : Observer.query) = chosen w c records q.selector q.order ~reading:true ~wanted:(Observer.wanted q)

let rec follow ?most (w : _ Catalog.work) c records (q : Observer.query) way =
  let limit = if q.limit = 0 then max_int else q.limit and any_order = Sorter.fields q.order = [] in
  limited_to most
    (match Matcher.near q.selector with
     | Some near when any_order ->
       let distance = Matcher.distance near in
       let all = Seq.concat_map List.to_seq (limited_to most (matching w records q.selector way)) in
       let by_distance = List.stable_sort (fun (a, _) (b, _) -> Float.compare a b) (List.of_seq (Seq.map (fun raw -> (distance (Raw.decode raw), raw)) all)) in
       Seq.return (List.of_seq (Seq.take limit (Seq.drop q.skip (Seq.map snd (List.to_seq by_distance)))))
     | _ when any_order || way.plan.sorted -> (
       match way.plan.instead with
       | None -> matching w records q.selector way ~skip:q.skip ~limit
       | Some (enough, other) -> (
         match soon w records q.selector way ~skip:q.skip ~limit ~most:enough with
         | Some found -> Seq.return found
         | None -> instead ?most w c records q way other))
     (* one more than there may be is enough to refuse *)
     | _ -> sorted w records q.selector q.order way ~skip:q.skip ~limit:(match most with Some most when most < limit -> most + 1 | _ -> limit))

and instead ?most w c records q { look; _ } plan =
  (match (w.effort, look) with Some effort, Some look -> Effort.in_vain effort look | _ -> ());
  follow ?most w c records q (way w c plan)

let find ?most w c q ~give =
  match Catalog.table w c with
  | None -> []
  | Some records -> List.concat (List.of_seq (Seq.map (List.map give) (follow ?most w c records q (planned w c records q))))

let project (q : Observer.query) raw =
  if Projection.positional q.projection then Observer.project q (Raw.decode raw)
  else Projection.apply q.projection (Raw.decode ?only:(Projection.fields q.projection) raw)

(* ---- in parts --------------------------------------------------------------------------------------------- *)

(* Behind the document with this key, or from the beginning if it is empty, as they lie in the collection, with what is still to be skipped
   and how many more are wanted. The plan stays good when indexes come and go, for it uses none. *)
type place = { plan : plan; key : string; skip : int; left : int }
type rest = After of place | Keys of string list

(* whether the documents come as they lie in the collection, so that their number does not matter *)
let as_they_lie (q : Observer.query) (plan : plan) =
  match plan.scans with
  | [ { source = Records; runs = [ _ ]; _ } ] -> plan.sorted && q.skip = 0 && q.limit = 0 && Matcher.near q.selector = None
  | _ -> false

let behind key plan =
  let there (s : _ Plan.scan) : Plan.range = if s.backwards then { lo = ""; hi = Some key } else { lo = key ^ "\000"; hi = None } in
  if key = "" then plan else within there plan

let take ~docs ~bytes ~give ~size batches =
  let rec go n used taken batch batches =
    match batch with
    | [] -> ( match batches () with Seq.Nil -> (List.rev taken, None) | Cons (batch, batches) -> go n used taken batch batches)
    | _ when n = docs -> (List.rev taken, Some (Seq.cons batch batches))
    | raw :: rest ->
      let x = give raw in
      let used = used + size x in
      if n > 0 && used > bytes then (List.rev taken, Some (Seq.cons batch batches)) else go (n + 1) used ((raw, x) :: taken) rest batches
  in
  go 0 0 [] [] batches

let rec after key = function k :: rest -> if String.equal k key then rest else after key rest | [] -> []
let last taken = Raw.key (fst (List.nth taken (List.length taken - 1)))

(* In a capped collection the oldest go, and with them perhaps some that were not read yet: that can only be known by the last one. *)
let check_place (w : _ Catalog.work) c records ~tail key =
  if key <> "" && (not (Place.by_id w c)) && Store.find w.txn records key = None then
    Refused.refuse 136 "CollectionScan died due to %s. Last seen record id: RecordId(%d)"
      (if tail then "failure to restore tailable cursor position" else "position in capped collection being deleted")
      (Place.number key)

(* From there on, and where that ends. One with a [tail] has no end: it goes on with what is written later. *)
let lying (w : _ Catalog.work) c records (q : Observer.query) ~tail ~take ~look place =
  check_place w c records ~tail place.key;
  let taken, more = take (matching w records q.selector { plan = behind place.key place.plan; look } ~skip:place.skip ~limit:place.left) in
  let left = if place.left = max_int then max_int else place.left - List.length taken in
  let from key = Some (After { place with key; skip = 0; left }) in
  match if more = None && tail then Store.first ~rev:true w.txn records else None with
  | None -> (taken, if more = None then None else from (last taken))
  | Some _ when taken = [] && place.skip > 0 -> ([], Some (After place))
  | Some newest -> (taken, from (Raw.key newest))

let next ?most ?(tail = false) (w : _ Catalog.work) c (q : Observer.query) ~from ~docs ~bytes ~give ~size =
  let take batches = take ~docs ~bytes ~give ~size batches in
  let keys taken = function [] -> (taken, None) | keys -> (taken, Some (Keys keys)) in
  let taken, rest =
    match (Catalog.table w c, from) with
    | None, _ -> ([], None)
    | Some records, None ->
      let way = planned w c records q in
      let left = if q.limit = 0 then max_int else q.limit in
      if tail || as_they_lie q way.plan then lying w c records q ~tail ~take ~look:way.look { plan = way.plan; key = ""; skip = q.skip; left }
      else
        (* of the others only the keys are kept *)
        let taken, more = take (follow ?most w c records q way) in
        keys taken (match more with None -> [] | Some more -> List.concat_map (List.map Raw.key) (List.of_seq more))
    | Some records, Some (After place) -> lying w c records q ~tail ~take ~look:(way w c place.plan).look place
    | Some records, Some (Keys all) ->
      let matches = matches w q.selector in
      let still key = match Store.find w.txn records key with Some raw when matches { raw with sure = false } -> [ raw ] | _ -> [] in
      let taken, more = take (Seq.map still (List.to_seq all)) in
      Option.iter (fun effort -> Effort.fetched effort (List.length taken)) w.effort;
      keys taken (if more = None then [] else after (last taken) all)
  in
  (List.map snd taken, rest)

let count (w : _ Catalog.work) c ?(most = max_int) selector =
  match Catalog.table w c with
  | None -> 0
  | Some records when Matcher.is_all selector -> min most (Store.entries w.txn records)
  | Some records ->
    let way = chosen w c records selector Sorter.none ~reading:false ~wanted:most in
    let plan = way.plan in
    let scan, close = open_ w.txn records way and test = test selector plan and matches = matches w selector in
    let rec go n =
      Catalog.keep_pace w;
      if n >= most || Scan.at_end scan then (close (); matched way n; min n most)
      else if plan.exact then go (n + Scan.skip scan ~most:(most - n))
      else
        let sure, others = Scan.count scan test in
        go (n + sure + List.length (List.filter matches others))
    in
    go 0

let all_matching (w : _ Catalog.work) c ?limit selector =
  match Catalog.table w c with
  | None -> Seq.empty
  | Some records -> matching w records selector ?limit (chosen w c records selector Sorter.none ~reading:true ~wanted:(Option.value ~default:max_int limit))

(* where the documents lie; [None] if one of them has something that only OCaml knows *)
let grouped (w : _ Catalog.work) by batches ~give =
  let group = Group.create by in
  let close = Store.hold w.txn (fun () -> Group.close group) in
  let found = if Seq.for_all (Group.add group) batches then Some (give (Group.result group)) else None in
  close ();
  found

let distinct w c selector key =
  let path = Path.parse key in
  match grouped w (Values path) (all_matching w c selector) ~give:List.of_seq with
  | Some values -> List.sort Bson.compare values
  | None ->
    let batches = all_matching w c selector in
    Distinct.values path (Seq.concat_map (fun batch -> List.to_seq (List.map (Raw.decode ~only:[ path.name ]) batch)) batches)

let weighed = 100_000

let weight (w : _ Catalog.work) c =
  let of_batch = List.fold_left (fun n (raw : Raw.t) -> n + raw.size) in
  let of_some = Seq.fold_left of_batch 0 (all_matching w c ~limit:weighed Matcher.all) in
  let all = Option.fold ~none:0 ~some:(Store.entries w.txn) (Catalog.table w c) in
  if all <= weighed then (of_some, true) else (int_of_float (float_of_int of_some /. float_of_int weighed *. float_of_int all), false)

let get (w : _ Catalog.work) c id ~give =
  Option.bind (Catalog.table w c) (fun records -> Option.map give (Option.bind (Place.find w c id) (Store.find w.txn records)))

let indexes w (c : Catalog.collection) =
  List.filter_map (fun (i : Catalog.index) -> if Catalog.usable w i && i.spec.name <> Key.id.name then Some i.spec else None) c.indexes

(* the first stages as a query of the collection *)
let first ?vars ?(sort = Bson.Document []) (find : Aggregate.find) =
  let sort = if find.sort = Bson.Document [] then sort else find.sort in
  Observer.query ?vars (Backend.query ~selector:find.selector ~sort ~skip:find.skip ?limit:find.limit ())

let rec aggregate_over ?most (w : _ Catalog.work) catalog docs pipeline =
  let read name selector =
    match Option.map (Views.below catalog w) (Catalog.existing ~within:w catalog name) with
    | None -> Seq.empty
    | Some (c, []) -> Seq.concat_map (fun batch -> List.to_seq (List.map Raw.decode batch)) (all_matching w c (Matcher.compile selector))
    | Some (c, stages) ->
      let pipeline = Aggregate.compile ~indexes:(indexes w c) (stages @ [ Bson.doc [ ("$match", selector) ] ]) in
      List.to_seq (aggregate ?most w catalog c pipeline)
  in
  Aggregate.run ?most ?pace:w.pace ~read pipeline docs

and aggregate ?most ?vars ?sort (w : _ Catalog.work) catalog c pipeline =
  let find, rest = Aggregate.split pipeline in
  let rest = Option.fold ~none:rest ~some:(fun effort -> Effort.through effort rest) w.effort in
  let q = first ?vars ?sort find in
  let found = match Catalog.table w c with None -> Seq.empty | Some records -> follow w c records q (planned w c records q) in
  let run stages docs = aggregate_over ?most w catalog docs stages in
  let arrived = ref 0 in
  let arriving = if w.effort = None then found else Seq.map (fun batch -> arrived := !arrived + List.length batch; batch) found in
  match Option.bind (Aggregate.grouping rest) (fun (by, after) -> grouped w (Fields by) arriving ~give:(run after)) with
  | Some docs -> Option.iter (fun effort -> Effort.together effort !arrived) w.effort; docs
  | None ->
    let decode = Raw.decode ?only:(Aggregate.fields rest) in
    run rest (Seq.concat_map (fun batch -> List.to_seq (List.map decode batch)) found)

let planned_as w c (q : Observer.query) =
  let nothing : _ Plan.t = { scans = []; merged = false; sorted = true; loose = false; exact = true; whole = false; instead = None } in
  let of_records records = shown (plan w c records q.selector q.order ~reading:true ~wanted:(Observer.wanted q)) in
  Option.fold ~none:nothing ~some:of_records (Catalog.table w c)

let explain w c (q : Observer.query) =
  match Catalog.table w c with
  | None -> Bson.doc [ ("stage", Bson.str "EOF") ]
  | Some records -> Plan.explain (choice w c records) (plan w c records q.selector q.order ~reading:true ~wanted:(Observer.wanted q))
