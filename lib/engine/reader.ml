open Query

let on_scan : (string -> selector:Bson.t -> unit) ref = ref (fun _ ~selector:_ -> ())

(* ---- what a plan leads to ------------------------------------------------------------------------ *)

type plan = Catalog.index Plan.t

(* there is room for one key only in the range of an id *)
let only (r : Plan.range) = if Index.is_id r then { r with hi = Some (r.lo ^ "\000") } else r
let one_id : _ Plan.scan -> _ = function { source = Records; runs = [ { ranges = [ r ]; _ } ]; _ } when Index.is_id r -> Some r.lo | _ -> None

let part records (s : Catalog.index Plan.scan) : Scan.part =
  match s.source with
  | Entries i -> { table = i.table; entries = true; backwards = s.backwards; runs = s.runs }
  | Records ->
    let runs = List.map (fun (r : Plan.run) -> { r with ranges = List.map only r.ranges }) s.runs in
    { table = records; entries = false; backwards = s.backwards; runs }

let open_ txn records ?at_once (plan : plan) =
  let once = match plan.scans with [ { source = Records; _ } ] -> false | [ { source = Entries i; _ } ] -> i.multikey | _ -> true in
  Store.scan txn ~records ~once ?at_once (List.map (part records) plan.scans)

(* what C is not sure about *)
let matches selector =
  let only = Matcher.fields selector in
  fun (raw : Raw.t) -> raw.sure || Matcher.matches selector (Raw.decode ?only raw)

let test selector (plan : plan) = if plan.exact then None else Some (Matcher.test selector)
let at_once = 256

(* The documents that match, [limit] of them but for the first [skip], in batches. *)
let matching (w : _ Catalog.work) records selector ?(skip = 0) ?(limit = max_int) (plan : plan) : Raw.t list Seq.t =
  let matches = matches selector and test = test selector plan in
  match plan.scans with
  | [ s ] when one_id s <> None ->
    let found = Option.bind (one_id s) (Store.find w.txn records) in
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
let sorted (w : _ Catalog.work) records selector order ~skip ~limit (plan : plan) : Raw.t list Seq.t =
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

let counted txn records scan ~most =
  let { Scan.table; runs; _ } = part records (Index.fit scan) in
  let range n r = if n >= most then n else n + Store.count txn table ~most:(most - n) r in
  List.fold_left (fun n (r : Plan.run) -> List.fold_left range n r.ranges) 0 runs

let choice (w : _ Catalog.work) (c : Catalog.collection) records : _ Plan.collection =
  { indexes = List.filter (Catalog.usable w) c.indexes;
    facts = (fun i -> { spec = i.spec; multikey = i.multikey; cut = i.cut });
    long_ids = c.long_ids;
    by_insertion = false;
    count = counted w.txn records }

let plan w c records selector order ~wanted : plan =
  let plan = Plan.choose (choice w c records) selector order ~wanted in
  let scans = List.map Index.fit plan.scans in
  let fits = List.for_all2 ( == ) scans plan.scans in
  { plan with scans; sorted = plan.sorted && fits; exact = plan.exact && fits }

let told (c : Catalog.collection) selector (plan : plan) =
  if plan.whole then !on_scan c.name ~selector:(Matcher.source selector);
  plan

(* ---- queries ------------------------------------------------------------------------------------------ *)

let limited_to most batches =
  match most with
  | None -> batches
  | Some most ->
    let n = ref 0 in
    Seq.map (fun batch -> n := !n + List.length batch; if !n > most then Refused.refuse 292 "more than %d documents for one query" most; batch) batches

let planned w c records (q : Observer.query) = told c q.selector (plan w c records q.selector q.order ~wanted:(Observer.wanted q))

let follow ?most w records (q : Observer.query) (plan : plan) =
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

(* The plan stays good when indexes come and go, for it uses none. *)
type rest = After of plan * string | Keys of string list

(* whether the documents come as they lie in the collection, so that their number does not matter *)
let as_they_lie (q : Observer.query) (plan : plan) =
  match plan.scans with
  | [ { source = Records; runs = [ _ ]; _ } ] -> plan.sorted && q.skip = 0 && q.limit = 0 && Matcher.nearest q.selector = None
  | _ -> false

let behind key (plan : plan) =
  let next = key ^ "\000" in
  let clip backwards (r : Store.range) =
    if backwards then if String.compare r.lo key >= 0 then None else Some { r with hi = Some (match r.hi with Some hi when hi < key -> hi | _ -> key) }
    else match r.hi with Some hi when String.compare hi next <= 0 -> None | _ -> Some { r with lo = max r.lo next }
  in
  let scan (s : _ Plan.scan) = { s with runs = List.map (fun (r : Plan.run) -> { r with ranges = List.filter_map (clip s.backwards) r.ranges }) s.runs } in
  { plan with scans = List.map scan plan.scans }

(* no more than so many documents and bytes, but one at least *)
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

let next ?most (w : _ Catalog.work) c (q : Observer.query) ~from ~docs ~bytes ~give ~size =
  let take = take ~docs ~bytes ~give ~size in
  let last taken = Raw.key (fst (List.nth taken (List.length taken - 1))) in
  let lying plan (taken, more) = (taken, if more = None then None else Some (After (plan, last taken))) in
  let keys taken = function [] -> (taken, None) | keys -> (taken, Some (Keys keys)) in
  let taken, rest =
    match (Catalog.table w c, from) with
    | None, _ -> ([], None)
    | Some records, None ->
      let plan = planned w c records q in
      if as_they_lie q plan then lying plan (take (follow w records q plan))
      else
        (* of the others only the keys are kept *)
        let taken, more = take (follow ?most w records q plan) in
        keys taken (match more with None -> [] | Some more -> List.concat_map (List.map Raw.key) (List.of_seq more))
    | Some records, Some (After (plan, key)) ->
      let plan = behind key plan in
      lying plan (take (matching w records q.selector plan))
    | Some records, Some (Keys all) ->
      let matches = matches q.selector in
      let still key = match Store.find w.txn records key with Some raw when matches { raw with sure = false } -> [ raw ] | _ -> [] in
      let taken, more = take (Seq.map still (List.to_seq all)) in
      keys taken (if more = None then [] else after (last taken) all)
  in
  (List.map snd taken, rest)

let count (w : _ Catalog.work) c selector =
  match Catalog.table w c with
  | None -> 0
  | Some records when Matcher.is_all selector -> Store.entries w.txn records
  | Some records ->
    let plan = told c selector (plan w c records selector Sorter.none ~wanted:max_int) in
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

let all_matching (w : _ Catalog.work) c selector =
  match Catalog.table w c with
  | None -> Seq.empty
  | Some records -> matching w records selector (told c selector (plan w c records selector Sorter.none ~wanted:max_int))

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

let get (w : _ Catalog.work) c id =
  Option.bind (Catalog.table w c) (fun records -> Option.map Raw.decode (Store.find w.txn records (Index.id id)))

let aggregate ?most ?vars (w : _ Catalog.work) catalog c stages =
  let read name selector =
    match Catalog.existing ~within:w catalog name with
    | Some c -> Seq.concat_map (fun batch -> List.to_seq (List.map Raw.decode batch)) (all_matching w c (Matcher.compile selector))
    | None -> Seq.empty
  in
  let head = Aggregate.split stages in
  let compile stages = Aggregate.compile ?vars ~read ?pace:w.pace stages in
  let rest = compile head.rest in
  let q = Observer.query ?vars (Backend.query ~selector:head.selector ~sort:head.sort ~skip:head.skip ?limit:head.limit ()) in
  let found = match Catalog.table w c with None -> Seq.empty | Some records -> follow w records q (planned w c records q) in
  let results stages docs = List.concat (List.of_seq (limited_to most (Seq.map (fun d -> [ d ]) (Aggregate.run stages docs)))) in
  let in_place =
    Option.bind (Grouping.of_stages head.rest) (fun (by, after) -> grouped w (Fields by) found ~give:(results (compile after)))
  in
  match in_place with
  | Some docs -> docs
  | None ->
    let only = Aggregate.fields head.rest in
    results rest (Seq.concat_map (fun batch -> List.to_seq (List.map (Raw.decode ?only) batch)) found)

let explain w c (q : Observer.query) =
  match Catalog.table w c with
  | None -> Bson.doc [ ("stage", Bson.str "EOF") ]
  | Some records -> Plan.explain (choice w c records) (plan w c records q.selector q.order ~wanted:(Observer.wanted q))
