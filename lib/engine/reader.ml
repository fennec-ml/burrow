open Query

let on_scan : (string -> selector:Bson.t -> unit) ref = ref (fun _ ~selector:_ -> ())

(* ---- what a plan leads to ------------------------------------------------------------------------ *)

let table (scan : Plan.scan) records = match scan.source with Records -> records | Entries i -> i.table

let part records (s : Plan.scan) : Scan.part =
  let entries = s.source <> Records in
  let runs = if entries then s.runs else List.map (fun (r : Plan.run) -> { r with ranges = List.map Plan.single r.ranges }) s.runs in
  { table = table s records; entries; backwards = s.backwards; runs }

let open_ txn records ?at_once (plan : Plan.t) =
  let once = match plan.scans with [ { source = Records; _ } ] -> false | [ { source = Entries i; _ } ] -> i.multikey | _ -> true in
  Store.scan txn ~records ~once ?at_once (List.map (part records) plan.scans)

(* what C is not sure about *)
let matches selector =
  let only = Matcher.fields selector in
  fun (raw : Raw.t) -> raw.sure || Matcher.matches selector (Raw.decode ?only raw)

let test selector (plan : Plan.t) = if plan.exact then None else Some (Matcher.test selector)
let at_once = 256

(* The documents that match, [limit] of them but for the first [skip], in batches. *)
let matching (w : _ Catalog.work) records selector ?(skip = 0) ?(limit = max_int) (plan : Plan.t) : Raw.t list Seq.t =
  let matches = matches selector and test = test selector plan in
  match plan.scans with
  | [ s ] when Plan.one_id s <> None ->
    let found = Option.bind (Plan.one_id s) (Store.find w.txn records) in
    let found = List.filter (fun raw -> plan.exact || matches { raw with sure = false }) (Option.to_list found) in
    if skip = 0 && found <> [] then Seq.return found else Seq.empty
  | _ ->
    let rec go ((scan, close) as s) skip limit () =
      Catalog.keep_pace w;
      if limit = 0 || Scan.at_end scan then (close (); Seq.Nil)
      else if skip > 0 && plan.exact then go s (skip - Scan.skip scan ~most:skip) limit ()
      else
        let batch = Scan.next scan test ~most:(if limit > at_once - skip then at_once else skip + limit) in
        match drop skip (if plan.exact then batch else List.filter matches batch) with
        | [], skip -> go s skip limit ()
        | batch, _ -> Seq.Cons (batch, go s 0 (limit - List.length batch))
    and drop skip = function _ :: rest when skip > 0 -> drop (skip - 1) rest | batch -> (batch, skip) in
    fun () -> go (open_ w.txn records plan ~at_once:(if limit > at_once - skip then at_once else skip + limit)) skip limit ()

(* the same, in another order *)
let sorted (w : _ Catalog.work) records selector order ~skip ~limit (plan : Plan.t) : Raw.t list Seq.t =
 fun () ->
  let matches = matches selector and test = test selector plan in
  let only = List.map (fun (name, _) -> Path.top name) (Sorter.fields order) in
  let encoded (v, down) = let e = Key_codec.encode v in if down then Key_codec.complement e else e in
  let key raw = String.concat "" (List.map encoded (Sorter.keys order (Raw.decode ~only raw))) in
  let scan, close_scan = open_ w.txn records plan in
  let sort = Sort.create ~skip ~limit in
  let close = Store.hold w.txn (fun () -> Sort.close sort) in
  while not (Scan.at_end scan) do
    Catalog.keep_pace w;
    List.iter (fun raw -> if matches raw then Sort.add sort raw ~key:(key raw)) (Sort.take sort scan test order)
  done;
  close_scan ();
  let rec go () =
    if Sort.at_end sort then (close (); Seq.Nil) else match Sort.next sort ~most:at_once with [] -> go () | batch -> Seq.Cons (batch, go)
  in
  go ()

(* for the choice of a plan *)
let counted txn records (scan : Plan.scan) ~most =
  let range n r = if n >= most then n else n + Store.count txn (table scan records) ~most:(most - n) r in
  List.fold_left (fun n (r : Plan.run) -> List.fold_left range n r.ranges) 0 scan.runs

let plan (w : _ Catalog.work) c records selector order ~limited =
  Plan.choose c selector order ~by_id:(Place.by_id w c) ~limited ~count:(counted w.txn records)

let told (c : Catalog.collection) selector (plan : Plan.t) =
  if plan.whole then !on_scan c.name ~selector:(Matcher.source selector);
  plan

(* ---- queries ------------------------------------------------------------------------------------------ *)

let limited_to most batches =
  match most with
  | None -> batches
  | Some most ->
    let n = ref 0 in
    Seq.map (fun batch -> n := !n + List.length batch; if !n > most then Refused.refuse 292 "more than %d documents for one query" most; batch) batches

let planned w c records (q : Observer.query) = told c q.selector (plan w c records q.selector q.order ~limited:(q.limit > 0))

let follow ?most w records (q : Observer.query) (plan : Plan.t) =
  let limit = if q.limit = 0 then max_int else q.limit and any_order = Sorter.fields q.order = [] in
  limited_to most
    (match Matcher.nearest q.selector with
     | Some distance when any_order ->
       let all = Seq.concat_map List.to_seq (limited_to most (matching w records q.selector plan)) in
       let by_distance = List.stable_sort (fun (a, _) (b, _) -> Float.compare a b) (List.of_seq (Seq.map (fun raw -> (distance (Raw.decode raw), raw)) all)) in
       Seq.return (List.of_seq (Seq.take limit (Seq.drop q.skip (Seq.map snd (List.to_seq by_distance)))))
     | _ when any_order || plan.sorted -> matching w records q.selector plan ~skip:q.skip ~limit
     (* one more than there may be is enough to refuse *)
     | _ -> sorted w records q.selector q.order plan ~skip:q.skip ~limit:(match most with Some most when most < limit -> most + 1 | _ -> limit))

let find ?most w c q ~give =
  match Catalog.table w c with
  | None -> []
  | Some records -> List.concat (List.of_seq (Seq.map (List.map give) (follow ?most w records q (planned w c records q))))

let project (q : Observer.query) raw =
  if Projection.positional q.projection then Observer.project q (Raw.decode raw)
  else Projection.apply q.projection (Raw.decode ?only:(Projection.fields q.projection) raw)

(* ---- in parts --------------------------------------------------------------------------------------------- *)

(* Behind the document with this key, or from the beginning if it is empty, as they lie in the collection, with what is still to be skipped
   and how many more are wanted. The plan stays good when indexes come and go, for it uses none. *)
type place = { plan : Plan.t; key : string; skip : int; left : int }
type rest = After of place | Keys of string list

(* whether the documents come as they lie in the collection, so that their number does not matter *)
let as_they_lie (q : Observer.query) (plan : Plan.t) =
  match plan.scans with
  | [ { source = Records; runs = [ _ ]; _ } ] -> plan.sorted && q.skip = 0 && q.limit = 0 && Matcher.nearest q.selector = None
  | _ -> false

let behind key (plan : Plan.t) =
  let next = key ^ "\000" in
  let clip backwards (r : Store.range) =
    if backwards then if String.compare r.lo key >= 0 then None else Some { r with hi = Some (match r.hi with Some hi when hi < key -> hi | _ -> key) }
    else match r.hi with Some hi when String.compare hi next <= 0 -> None | _ -> Some { r with lo = max r.lo next }
  in
  let scan (s : Plan.scan) = { s with runs = List.map (fun (r : Plan.run) -> { r with ranges = List.filter_map (clip s.backwards) r.ranges }) s.runs } in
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
let lying (w : _ Catalog.work) c records (q : Observer.query) ~tail ~take place =
  check_place w c records ~tail place.key;
  let taken, more = take (matching w records q.selector (behind place.key place.plan) ~skip:place.skip ~limit:place.left) in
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
      let plan = planned w c records q in
      if tail || as_they_lie q plan then lying w c records q ~tail ~take { plan; key = ""; skip = q.skip; left = (if q.limit = 0 then max_int else q.limit) }
      else
        (* of the others only the keys are kept *)
        let taken, more = take (follow ?most w records q plan) in
        keys taken (match more with None -> [] | Some more -> List.concat_map (List.map Raw.key) (List.of_seq more))
    | Some records, Some (After place) -> lying w c records q ~tail ~take place
    | Some records, Some (Keys all) ->
      let matches = matches q.selector in
      let still key = match Store.find w.txn records key with Some raw when matches { raw with sure = false } -> [ raw ] | _ -> [] in
      let taken, more = take (Seq.map still (List.to_seq all)) in
      keys taken (if more = None then [] else after (last taken) all)
  in
  (List.map snd taken, rest)

let no_order = Sorter.compile (Bson.Document [])

let count (w : _ Catalog.work) c selector =
  match Catalog.table w c with
  | None -> 0
  | Some records when Matcher.is_all selector -> Store.entries w.txn records
  | Some records ->
    let plan = told c selector (plan w c records selector no_order ~limited:false) in
    let scan, close = open_ w.txn records plan and test = test selector plan and matches = matches selector in
    let rec go n =
      Catalog.keep_pace w;
      if Scan.at_end scan then (close (); n)
      else if plan.exact then go (n + Scan.skip scan ~most:max_int)
      else
        let sure, others = Scan.count scan test in
        go (n + sure + List.length (List.filter matches others))
    in
    go 0

let all_matching (w : _ Catalog.work) c ?limit selector =
  match Catalog.table w c with
  | None -> Seq.empty
  | Some records -> matching w records selector ?limit (told c selector (plan w c records selector no_order ~limited:(limit <> None)))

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
  List.filter_map (fun (i : Catalog.index) -> if Catalog.usable w i && i.spec.name <> Place.ids.name then Some i.spec else None) c.indexes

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
  let q = first ?vars ?sort find in
  let found = match Catalog.table w c with None -> Seq.empty | Some records -> follow w records q (planned w c records q) in
  let run stages docs = aggregate_over ?most w catalog docs stages in
  match Option.bind (Aggregate.grouping rest) (fun (by, after) -> grouped w (Fields by) found ~give:(run after)) with
  | Some docs -> docs
  | None ->
    let decode = Raw.decode ?only:(Aggregate.fields rest) in
    run rest (Seq.concat_map (fun batch -> List.to_seq (List.map decode batch)) found)

let explain w c (q : Observer.query) =
  match Catalog.table w c with
  | None -> Bson.doc [ ("stage", Bson.str "EOF") ]
  | Some records -> Plan.explain (plan w c records q.selector q.order ~limited:(q.limit > 0))
