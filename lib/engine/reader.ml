open Query

let on_scan : (string -> selector:Bson.t -> unit) ref = ref (fun _ ~selector:_ -> ())

(* ---- what a plan leads to ------------------------------------------------------------------------ *)

type plan = Catalog.index Plan.t

let one_id : _ Plan.scan -> _ = function { source = Records; points = true; runs = [ { ranges = [ { lo; _ } ]; _ } ]; _ } -> Some lo | _ -> None

let table records (s : Catalog.index Plan.scan) = match s.source with Records -> records | Entries i -> i.table

(* a plan that is followed, and who wants to know what that takes *)
type way = { plan : plan; look : Effort.look option }

let matched { look; _ } n = Option.iter (fun look -> Effort.match_ look n) look

(* what was read of each run, in both of its parts if there are two *)
let by_run (plan : plan) passed =
  let sum at (s : _ Plan.scan) =
    let runs = List.length s.runs and parts = if plan.merged then 1 else List.length (Plan.parts s) in
    (at + (parts * runs), Array.init runs (fun i -> passed.(at + i) + if parts = 2 then passed.(at + runs + i) else 0))
  in
  Array.concat (snd (List.fold_left_map sum 0 plan.scans))

let open_ txn records ?at_once { plan; look } =
  let run (s : _ Plan.scan) (r : Plan.run) : Scan.run =
    let index = match s.source with Records -> false | Entries _ -> true in
    (* in the range of an id there is room for one key *)
    let only (r : Plan.range) = { r with hi = Some (r.lo ^ "\000") } in
    { table = table records s; index; prefix = r.prefix; ranges = (if s.points && not index then List.map only r.ranges else r.ranges); values = s.values }
  in
  let part (scans : _ Plan.scan list) : Scan.part =
    { backwards = List.exists (fun (s : _ Plan.scan) -> s.backwards) scans; runs = List.concat_map (fun (s : _ Plan.scan) -> List.map (run s) s.runs) scans;
      certain = List.for_all (fun (s : _ Plan.scan) -> s.certain) scans }
  in
  let once = List.exists (fun (s : _ Plan.scan) -> s.once) plan.scans in
  let whole = if plan.exact then max_int else Index.whole (Entries ()) in
  let ending = Option.map (fun look scan -> Effort.read look ~passed:(by_run plan (Scan.passed scan)) ~documents:(Scan.documents scan)) look in
  let parts = if plan.merged then [ part plan.scans ] else List.map (fun s -> part [ s ]) (List.concat_map Plan.parts plan.scans) in
  Store.scan txn ~records ~how:{ once; each = 0; whole } ?at_once ?ending parts

(* what C is not sure about; a document can take long, so others go on after each *)
let matches w selector =
  let only = Matcher.fields selector in
  fun (raw : Raw.t) -> raw.sure || begin Catalog.keep_pace w; Matcher.matches selector (Raw.decode ?only raw) end

let test selector (plan : plan) = if plan.exact then None else Some (Matcher.test selector)
(* ---- the documents bit by bit ---------------------------------------------------------------------- *)

let at_once = 256

(* [next] gives those that match, no more than so many, and can give none before the end. [pass] is there if nobody has to look at them. *)
type source = { next : int -> Raw.t list; pass : (int -> int) option; at_end : unit -> bool; documents : unit -> int; close : unit -> unit }

let scanning (w : _ Catalog.work) records selector ~wanted ({ plan; _ } as way) =
  let matches = matches w selector and test = test selector plan in
  let scan, close = open_ w.txn records way ~at_once:(min at_once wanted) in
  { next = (fun most -> let batch = Scan.next scan test ~most in if plan.exact then batch else List.filter matches batch);
    pass = (if plan.exact then Some (fun most -> Scan.skip scan ~most) else None);
    at_end = (fun () -> Scan.at_end scan);
    documents = (fun () -> Scan.documents scan);
    close }

(* The nearest ones first, and what says how far one of them is. If nobody knows how many are wanted, it begins with a few. *)
let nearing (w : _ Catalog.work) records (near : Matcher.near) ~wanted ?behind look (n : Catalog.index Plan.nearest) =
  let path = Path.parse near.field and matches = matches w near.others and from = Matcher.distance near in
  let distance raw = from (Raw.decode ~only:[ path.name ] raw) in
  let measure raw = if matches raw then let d = distance raw in if Geo.is_in_range near.centre d then Some d else None else None in
  let way : Near.way =
    { table = n.index.table; begins = n.begins; values = n.beside; frame = n.frame; points = n.points; once = n.again; whole = Index.whole (Entries n.index); behind }
  in
  let ending = Option.map (fun look search -> Effort.read look ~passed:[| Near.keys search |] ~documents:(Near.documents search)) look in
  let search, close = Store.nearest w.txn ~records ~at_once:(min at_once wanted) ?ending way near.centre in
  let most = ref (if wanted <= at_once then wanted else 32) in
  let next wanted =
    let found = Near.next search ~path ~certain:n.certain ~others:(Matcher.test near.others) ~most:(min wanted !most) ~measure in
    most := min at_once (2 * !most);
    found
  in
  (Near.far search ~path ~distance, { next; pass = None; at_end = (fun () -> Near.at_end search); documents = (fun () -> Near.documents search); close })

let source w records selector ~wanted way =
  match (way.plan.nearest, Matcher.near selector) with
  | Some n, Some near -> snd (nearing w records near ~wanted way.look n)
  | _ -> scanning w records selector ~wanted way

let rec drop skip = function _ :: rest when skip > 0 -> drop (skip - 1) rest | batch -> (batch, skip)
let up_to skip limit = if limit > max_int - skip then max_int else skip + limit

(* The documents that match, [limit] of them but for the first [skip], in batches. *)
let matching (w : _ Catalog.work) records selector ?(skip = 0) ?(limit = max_int) ({ plan; look } as way) : Raw.t list Seq.t =
  match plan.scans with
  | [ s ] when one_id s <> None ->
    let found = Option.to_list (Option.bind (one_id s) (Store.find w.txn records)) in
    Option.iter (Effort.by_key ~found:(List.length found)) look;
    let found = List.filter (fun raw -> plan.exact || matches w selector { raw with sure = false }) found in
    matched way (List.length found);
    if skip = 0 && found <> [] then Seq.return found else Seq.empty
  | _ ->
    let rec go s skip limit () =
      Catalog.keep_pace w;
      if limit = 0 || s.at_end () then (s.close (); Seq.Nil)
      else
        match s.pass with
        | Some pass when skip > 0 ->
          let passed = pass skip in
          matched way passed;
          go s (skip - passed) limit ()
        | _ -> (
          let batch = s.next (if limit > at_once - skip then at_once else skip + limit) in
          matched way (List.length batch);
          match drop skip batch with [], skip -> go s skip limit () | batch, _ -> Seq.Cons (batch, go s 0 (limit - List.length batch)))
    in
    fun () -> go (source w records selector ~wanted:(up_to skip limit) way) skip limit ()

(* The first of them, if they are among so many documents. The source stays open. *)
let soon (w : _ Catalog.work) way s ~skip ~limit ~most =
  let rec go left found =
    Catalog.keep_pace w;
    if left = 0 || s.at_end () then Some (fst (drop skip (List.concat (List.rev found))))
    else if s.documents () > most then None
    else begin
      let batch = s.next left in
      matched way (List.length batch);
      go (left - List.length batch) (batch :: found)
    end
  in
  go (up_to skip limit) []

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
  let ranges = List.concat_map Plan.all_ranges (Index.fit scan).runs and table = table records scan in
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
    by_distance = true;
    documents = Store.entries w.txn records;
    estimate = estimate w.txn records;
    costs = { lying = 5; fetched = 15; placed = 0; sorted = 60 } }

(* with one index only, if somebody has said so: any way through it is better than one without *)
let hinted (w : _ Catalog.work) (c : Catalog.collection) (all : _ Plan.collection) =
  match w.hint with
  | Some (name, index) when String.equal name c.name ->
    let id_index = match Catalog.kind w c with Clustered { name; _ } -> name | _ -> Key.id.name in
    let indexes = List.filter (fun (i : Catalog.index) -> String.equal i.spec.name index) all.indexes in
    let by_id = all.by_id && String.equal index id_index in
    if indexes = [] && not by_id then Refused.refuse 2 "hint provided does not correspond to an existing index";
    let estimate (scan : _ Plan.scan) = match scan.source with Records when indexes <> [] -> 1 lsl 40 | _ -> all.estimate scan in
    (indexes, { all with indexes; by_id; documents = 0; estimate })
  | _ -> ([], all)

let whole_index (i : Catalog.index) order : plan =
  let runs = [ { Plan.prefix = 0; ranges = [ Plan.everything ]; inside = [] } ] and once = List.exists (( <> ) 0) i.arrays in
  { scans = [ { source = Entries i; runs; points = false; values = []; backwards = false; once; certain = false; expected = None } ];
    nearest = None; merged = false; sorted = Sorter.fields order = []; loose = false; exact = false; whole = true; instead = None }

let plan w c records selector order ~reading ~wanted =
  let hint, choice = hinted w c (choice w c records) in
  let plan = Plan.choose choice selector order ~reading ~wanted in
  match (hint, plan.scans) with
  | [ i ], [ { source = Records; _ } ] when not (Sorter.natural order) -> whole_index i order
  | _ -> Index.fitting plan

let shown (plan : plan) : Plan.about Plan.t =
  let scan (s : _ Plan.scan) = { s with source = (match s.source with Records -> Plan.Records | Entries i -> Entries (about i)) } in
  let nearest = Option.map (fun (n : _ Plan.nearest) -> { n with index = about n.index }) plan.nearest in
  { plan with scans = List.map scan plan.scans; nearest; instead = None }

let way (w : _ Catalog.work) (c : Catalog.collection) plan = { plan; look = Option.map (fun effort -> Effort.look effort c.name (shown plan)) w.effort }

let chosen w (c : Catalog.collection) records selector order ~reading ~wanted =
  let plan = plan w c records selector order ~reading ~wanted in
  if plan.whole then !on_scan c.name ~selector:(Matcher.source selector);
  way w c plan

(* a plan in the place of one that was in vain *)
let another (w : _ Catalog.work) c { look; _ } plan =
  (match (w.effort, look) with Some effort, Some look -> Effort.in_vain effort look | _ -> ());
  way w c plan

(* ---- queries ------------------------------------------------------------------------------------------ *)

let limited_to most batches =
  match most with
  | None -> batches
  | Some most ->
    let n = ref 0 in
    Seq.map (fun batch -> n := !n + List.length batch; if !n > most then Refused.refuse 292 "more than %d documents for one query" most; batch) batches

let planned ?(now = max_int) w c records (q : Observer.query) = chosen w c records q.selector q.order ~reading:true ~wanted:(min now (Observer.wanted q))

(* from near to far, where no index gives them so *)
let by_distance ?most w records (q : Observer.query) near way =
  let distance = Matcher.distance near and only = Matcher.fields q.selector in
  let nearest = Best.make (Observer.wanted q) (fun (a, _) (b, _) -> Float.compare a b) in
  let add raw = Best.add nearest (distance (Raw.decode ?only raw), raw) in
  Seq.iter (List.iter add) (limited_to (if q.limit = 0 then most else None) (matching w records q.selector way));
  Seq.return (List.of_seq (Seq.drop q.skip (Seq.map snd (List.to_seq (Best.list nearest)))))

let rec follow ?most (w : _ Catalog.work) c records (q : Observer.query) way =
  let limit = if q.limit = 0 then max_int else q.limit and any_order = Sorter.fields q.order = [] in
  limited_to most
    (match Matcher.near q.selector with
     | Some near when any_order && Option.is_none way.plan.nearest -> by_distance ?most w records q near way
     | _ when any_order || way.plan.sorted -> (
       match way.plan.instead with
       | None -> matching w records q.selector way ~skip:q.skip ~limit
       | Some (enough, other) -> (
         let source = source w records q.selector ~wanted:(up_to q.skip limit) way in
         let found = soon w way source ~skip:q.skip ~limit ~most:enough in
         source.close ();
         match found with
         | Some found -> Seq.return found
         | None -> follow ?most w c records q (another w c way other)))
     (* one more than there may be is enough to refuse *)
     | _ -> sorted w records q.selector q.order way ~skip:q.skip ~limit:(match most with Some most when most < limit -> most + 1 | _ -> limit))

let found ?most w c q = match Catalog.table w c with None -> Seq.empty | Some records -> follow ?most w c records q (planned w c records q)
let find ?most w c q ~give = List.concat (List.of_seq (Seq.map (List.map give) (found ?most w c q)))

let project (q : Observer.query) raw =
  if Projection.positional q.projection then Observer.project q (Raw.decode raw)
  else Projection.apply q.projection (Raw.decode ?only:(Projection.fields q.projection) raw)

(* ---- in parts --------------------------------------------------------------------------------------------- *)

(* Behind the document with this key, or from the beginning if it is empty, as they lie in the collection, with what is still to be skipped
   and how many more are wanted. The plan stays good when indexes come and go, for it uses none. *)
type place = { plan : plan; key : string; skip : int; left : int }

(* By this index from near to far, behind the document that is so far away and has this key. *)
type farther = { index : string; behind : float * string; left : int }
type rest = After of place | Farther of farther | Keys of string list

(* whether the documents come as they lie in the collection, so that their number does not matter *)
let as_they_lie (q : Observer.query) (plan : plan) =
  match plan.scans with
  | [ { source = Records; runs = [ _ ]; _ } ] -> plan.sorted && q.skip = 0 && q.limit = 0 && Matcher.near q.selector = None
  | _ -> false

let behind key (plan : plan) =
  let next = key ^ "\000" in
  let clip backwards (r : Store.range) =
    if backwards then if String.compare r.lo key >= 0 then None else Some { r with hi = Some (match r.hi with Some hi when hi < key -> hi | _ -> key) }
    else match r.hi with Some hi when String.compare hi next <= 0 -> None | _ -> Some { r with lo = max r.lo next }
  in
  let scan (s : _ Plan.scan) = { s with runs = List.map (fun (r : Plan.run) -> { r with ranges = List.filter_map (clip s.backwards) r.ranges }) s.runs } in
  if key = "" then plan else { plan with scans = List.map scan plan.scans }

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

(* What is near, and where that ends: so many documents, if they are found among so many. *)
let approaching ?behind (w : _ Catalog.work) records (near : Matcher.near) way (n : _ Plan.nearest) ~skip ~left ~docs ~most ~take =
  let now = if docs < left then docs + 1 else left in
  let far, source = nearing w records near ~wanted:(up_to skip now) ?behind way.look n in
  let part found =
    match take (Seq.return found) with
    | taken, None -> (taken, None)
    | taken, Some _ ->
      let last = fst (List.nth taken (List.length taken - 1)) in
      let behind = (far last, Raw.key last) and left = if left = max_int then max_int else left - List.length taken in
      (taken, Some (Farther { index = n.index.spec.name; behind; left }))
  in
  let part = Option.map part (soon w way source ~skip ~limit:now ~most) in
  source.close ();
  part

let farther w (c : Catalog.collection) records (q : Observer.query) { index; behind; left } ~docs ~take =
  let index_there (i : Catalog.index) = String.equal i.spec.name index && Catalog.usable w i in
  let plan = Option.bind (List.find_opt index_there c.indexes) (Plan.towards (choice w c records) q.selector) in
  match (plan, Matcher.near q.selector) with
  | Some ({ nearest = Some n; _ } as plan), Some near -> Option.get (approaching ~behind w records near (way w c plan) n ~skip:0 ~left ~docs ~most:max_int ~take)
  | _ -> Refused.refuse 175 "query plan killed :: index '%s' dropped" index

let next ?most ?(tail = false) (w : _ Catalog.work) c (q : Observer.query) ~from ~docs ~bytes ~give ~size =
  let take batches = take ~docs ~bytes ~give ~size batches in
  let keys taken = function [] -> (taken, None) | keys -> (taken, Some (Keys keys)) in
  let taken, rest =
    match (Catalog.table w c, from) with
    | None, _ -> ([], None)
    | Some records, None -> (
      let near = Matcher.near q.selector and left = if q.limit = 0 then max_int else q.limit in
      let way = planned w c records q ~now:(if Option.is_none near then max_int else up_to q.skip (up_to docs 1)) in
      (* of the others only the keys are kept *)
      let all way =
        let taken, more = take (follow ?most w c records q way) in
        keys taken (match more with None -> [] | Some more -> List.concat_map (List.map Raw.key) (List.of_seq more))
      in
      match (near, way.plan) with
      | Some near, { nearest = Some n; instead = other; _ } -> (
        let most = Option.fold ~none:max_int ~some:fst other in
        match approaching w records near way n ~skip:q.skip ~left ~docs ~most ~take with
        | Some part -> part
        | None -> all (another w c way (snd (Option.get other))))
      | _ when tail || as_they_lie q way.plan -> lying w c records q ~tail ~take ~look:way.look { plan = way.plan; key = ""; skip = q.skip; left }
      | _ -> all way)
    | Some records, Some (Farther place) -> farther w c records q place ~docs ~take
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

let no_collection name = Refused.refuse 26 "$geoNear needs a collection to run, but %s does not exist" name

let rec aggregate_over ?most (w : _ Catalog.work) catalog docs pipeline =
  let other name = Option.map (Views.below catalog w) (Catalog.existing ~within:w catalog name) in
  let read name selector =
    let q = Observer.query (Backend.query ~selector ()) in
    let is_near = Option.is_some (Matcher.near q.selector) in
    match other name with
    | None -> if is_near then no_collection name else Seq.empty
    | Some (c, []) -> Seq.concat_map (fun batch -> List.to_seq (List.map Raw.decode batch)) (found w c q)
    | Some _ when is_near -> Nearby.not_first ()
    | Some (c, stages) ->
      let pipeline = Aggregate.compile ~indexes:(indexes w c) (stages @ [ Bson.doc [ ("$match", selector) ] ]) in
      List.to_seq (aggregate ?most w catalog c pipeline)
  in
  let indexes name = match other name with None -> no_collection name | Some (c, []) -> indexes w c | Some _ -> Nearby.not_first () in
  Aggregate.run ?most ?pace:w.pace ~read ~indexes pipeline docs

and aggregate ?most ?vars ?sort (w : _ Catalog.work) catalog c pipeline =
  if Aggregate.is_near pipeline && Catalog.table w c = None then no_collection c.name;
  let find, rest = Aggregate.split pipeline in
  let rest = Option.fold ~none:rest ~some:(fun effort -> Effort.through effort rest) w.effort in
  let q = first ?vars ?sort find in
  let found = found w c q in
  let run stages docs = aggregate_over ?most w catalog docs stages in
  let arrived = ref 0 in
  let arriving = if w.effort = None then found else Seq.map (fun batch -> arrived := !arrived + List.length batch; batch) found in
  match Option.bind (Aggregate.grouping rest) (fun (by, after) -> grouped w (Fields by) arriving ~give:(run after)) with
  | Some docs -> Option.iter (fun effort -> Effort.together effort !arrived) w.effort; docs
  | None ->
    let decode = Raw.decode ?only:(Aggregate.fields rest) in
    run rest (Seq.concat_map (fun batch -> List.to_seq (List.map decode batch)) found)

let planned_as w c (q : Observer.query) =
  let nothing : _ Plan.t = { scans = []; nearest = None; merged = false; sorted = true; loose = false; exact = true; whole = false; instead = None } in
  let of_records records = shown (plan w c records q.selector q.order ~reading:true ~wanted:(Observer.wanted q)) in
  Option.fold ~none:nothing ~some:of_records (Catalog.table w c)

let explain w c (q : Observer.query) =
  match Catalog.table w c with
  | None -> Bson.doc [ ("stage", Bson.str "EOF") ]
  | Some records -> Plan.explain (choice w c records) (plan w c records q.selector q.order ~reading:true ~wanted:(Observer.wanted q))
