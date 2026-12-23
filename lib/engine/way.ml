open Query

type plan = Catalog.index Plan.t
type t = { plan : plan; look : Effort.look option }

let on_scan : (string -> selector:Bson.t -> unit) ref = ref (fun _ ~selector:_ -> ())

(* ---- what there is to choose from ------------------------------------------------------------------ *)

let table w records (s : Catalog.index Plan.scan) = match s.source with Records -> records | Entries i -> Catalog.to_read w i

(* of many ranges only some are looked at *)
let estimate (w : _ Catalog.work) records scan =
  let ranges = List.concat_map Plan.all_ranges (Index.fit scan).runs and table = table w records scan in
  let count = List.fold_left (fun n range -> n + Store.estimate w.txn table range) 0 in
  let all = List.length ranges and most = 16 in
  if all <= most then count ranges
  else
    let some = List.filteri (fun i _ -> i mod (all / most) = 0) ranges in
    count some * all / List.length some

let run w records (s : _ Plan.scan) (r : Plan.run) : Scan.run =
  let index = match s.source with Records -> false | Entries _ -> true in
  (* in the range of an id there is room for one key *)
  let only (r : Plan.range) = { r with hi = Some (r.lo ^ "\000") } in
  { table = table w records s; index; prefix = r.prefix; ranges = (if s.points && not index then List.map only r.ranges else r.ranges); values = s.values }

let part w records scans : Scan.part =
  { backwards = List.exists (fun (s : _ Plan.scan) -> s.backwards) scans;
    runs = List.concat_map (fun (s : _ Plan.scan) -> List.map (run w records s) s.runs) scans;
    certain = List.for_all (fun (s : _ Plan.scan) -> s.certain) scans }

(* A few steps through the first of its ranges that has anything stand for all of them. *)
let tried (w : _ Catalog.work) records scan ~entries ~steps : Plan.reads =
  let table = table w records scan and runs = List.concat_map (fun (r : Plan.run) -> List.map (fun range -> (r, range)) (Plan.all_ranges r)) (Index.fit scan).runs in
  let has_some (_, range) = Store.estimate w.txn table range > 0 in
  match if List.compare_length_with runs 1 = 0 then runs else List.filter has_some (List.filteri (fun i _ -> i < 8) runs) with
  | [] -> { read = entries; fit = entries }
  | (run, range) :: _ ->
    let how = { Scan.once = false; each = 0; nulls = 0; whole = Index.whole (Entries ()) } in
    let only = { scan with runs = [ { run with ranges = [ range ]; inside = [] } ] } in
    let trial, close = Store.scan w.txn ~records ~how ~at_once:0 [ part w records [ only ] ] in
    let { Scan.read; fit; all } = Scan.try_ trial ~steps in
    close ();
    let of_all n = Int.min entries (n * entries / Int.max 1 all) in
    { read = of_all read; fit = of_all fit }

let about (i : Catalog.index) : Plan.about = { spec = i.spec; arrays = i.arrays; cut = i.cut }

let collection (w : _ Catalog.work) (c : Catalog.collection) records : _ Plan.collection =
  let by_id = Place.by_id w c in
  { collation = c.collation;
    indexes = List.filter (Catalog.usable w) c.indexes;
    insisted = false;
    about;
    by_id;
    long_ids = c.long_ids;
    ties_by_id = by_id;
    as_inserted = false;
    documents = Store.entries w.txn records;
    estimate = estimate w records;
    tried = tried w records;
    costs = { lying = 5; tested = 4; fetched = 20; placed = 0; compared = 3; sorted = 40 } }

(* ---- an index that somebody insists on ---------------------------------------------------------------- *)

(* or nothing for that of the ids, by which the documents lie *)
let named (w : _ Catalog.work) (c : Catalog.collection) (all : _ Plan.collection) name =
  let id_index = match Catalog.kind w c with Clustered { name; _ } -> name | _ -> Key.id.name in
  match List.find_opt (fun (i : Catalog.index) -> String.equal i.spec.name name && not i.spec.hidden) all.indexes with
  | None when not (all.by_id && String.equal name id_index) -> Refused.refuse 2 "hint provided does not correspond to an existing index"
  | found -> found

let insisting (index : Catalog.index option) selector (all : _ Plan.collection) =
  match index with
  | None -> { all with indexes = [] }
  | Some { spec = { kind = Wildcard; _ }; _ } ->
    (* It has no entries here. What it could find in MongoDB is found among all documents. *)
    if Option.fold ~none:false ~some:(List.for_all (String.equal "_id")) (Matcher.fields selector) then Refused.refuse 291 "No query solutions";
    { all with indexes = []; by_id = false }
  | Some i -> { all with indexes = [ i ]; by_id = false; insisted = true }

let from_key_to_key (c : Catalog.collection) (index : Catalog.index option) { Catalog.min; max; collation; _ } : Plan.range =
  let spec, longest = match index with Some i -> (i.spec, Index.whole (Entries i)) | None -> (Key.id_in c.collation, Index.whole Records) in
  let is_alike v = Collation.same spec.collation collation || not (Collation.has_text v) in
  let key v =
    if spec.kind <> Ordered || List.map fst (Bson.fields v) <> List.map (fun (f : Key.field) -> f.name) spec.fields || not (is_alike v) then
      Refused.refuse 51174 "The index chosen is not compatible with min/max";
    let key = Key.key spec (List.map snd (Bson.fields v)) in
    if String.length key > longest then Refused.refuse 72 "min and max can have no more than %d bytes in Burrow" longest;
    key
  in
  let lo = Option.fold ~none:"" ~some:key min and hi = Option.map key max in
  if Option.fold ~none:false ~some:(fun hi -> String.compare hi lo <= 0) hi then
    Refused.refuse 51175 "The value provided for min() does not come before the value provided for max() in the hinted index";
  { lo; hi }

(* ---- making a plan ------------------------------------------------------------------------------------- *)

let shown plan = Plan.map about plan
let again (w : _ Catalog.work) (c : Catalog.collection) plan = { plan; look = Option.map (fun effort -> Effort.look effort ~uuid:c.uuid c.name (shown plan)) w.effort }

let instead (w : _ Catalog.work) way plan =
  match (w.effort, way.look) with
  | Some effort, Some look -> { plan; look = Some (Effort.instead effort look (shown plan)) }
  | _ -> { plan; look = None }

let plan (w : _ Catalog.work) (c : Catalog.collection) records selector order ~reading ~wanted =
  let all = collection w c records in
  let choose all = Index.fitting (Plan.choose_near all selector order ~reading ~wanted) in
  match w.hint with
  | Some ({ on; index; min; max; _ } as hint) when String.equal on c.name ->
    if Sorter.natural order then Refused.refuse 2 "index hint not allowed with $natural sort order";
    if Option.is_some (Matcher.text selector) then Refused.refuse 2 "text and hint not allowed in same query";
    let index = named w c all index in
    if min = None && max = None then choose (insisting index selector all)
    else
      let range = from_key_to_key c index hint in
      { (Plan.within (fun _ -> range) (choose (insisting index selector all))) with whole = false }
  | _ -> choose all

let one_of_each (w : _ Catalog.work) (c : Catalog.collection) records ?collation selector one ~other =
  let all = collection w c records in
  let all = match w.hint with Some { on; index; _ } when String.equal on c.name -> insisting (named w c all index) selector all | _ -> all in
  Option.map Index.fitting (Plan.one_of_each all ?collation selector one ~other)

let followed w (c : Catalog.collection) selector (plan : plan) =
  if plan.whole then !on_scan c.name ~selector:(Matcher.source selector);
  again w c plan

let choose w c records selector order ~reading ~wanted = followed w c selector (plan w c records selector order ~reading ~wanted)

let toward w (c : Catalog.collection) records ~index selector =
  let there = List.find_opt (fun (i : Catalog.index) -> String.equal i.spec.name index && Catalog.usable w i) c.indexes in
  match Option.bind there (Plan.towards (collection w c records) selector) with
  | Some plan -> again w c plan
  | None -> Refused.refuse 175 "query plan killed :: index '%s' dropped" index

let explain w c records plan = Plan.explain (collection w c records) plan
let expected w records (plan : plan) = List.fold_left (fun n scan -> n + estimate w records scan) 0 plan.scans

(* ---- following ---------------------------------------------------------------------------------------- *)

let one_id way =
  match way.plan.scans with [ { source = Records; points = true; runs = [ { ranges = [ { lo; _ } ]; _ } ]; _ } ] -> Some lo | _ -> None

(* What was read of each run, scan by scan. If there are two parts of one scan, both have all of its runs. *)
let passed (plan : plan) counts =
  let at = ref 0 in
  let of_scan (s : _ Plan.scan) =
    let runs = List.length s.runs and parts = if plan.merged then 1 else List.length (Plan.parts s) in
    let sum = Array.make runs 0 in
    Array.iteri (fun i n -> sum.(i mod runs) <- sum.(i mod runs) + n) (Array.sub counts !at (runs * parts));
    at := !at + (runs * parts);
    sum
  in
  Array.concat (List.map of_scan plan.scans)

(* where there is nothing to look at the documents for, no key was cut *)
let whole (plan : plan) = if plan.exact then max_int else Index.whole (Entries ())

let scan (w : _ Catalog.work) records ?at_once ({ plan; look } : t) =
  let parts = if plan.merged then [ plan.scans ] else List.map (fun s -> [ s ]) (List.concat_map Plan.parts plan.scans) in
  let once = List.exists (fun (s : _ Plan.scan) -> s.once) plan.scans in
  let tell look scan = Effort.read look (passed plan (Scan.passed scan)) ~documents:(Scan.documents scan) in
  Store.scan w.txn ~records ~how:{ once; each = plan.each; nulls = plan.nulls; whole = whole plan } ?at_once ?ending:(Option.map tell look) (List.map (part w records) parts)

let nearest (w : _ Catalog.work) records ~at_once ?behind { look; _ } (n : Catalog.index Plan.nearest) centre =
  let way : Near.way =
    { table = Catalog.to_read w n.index; begins = n.begins; values = n.beside; frame = n.frame; points = n.points; once = n.again;
      whole = Index.whole (Entries n.index); behind }
  in
  let tell look near = Effort.read look [| Near.keys near |] ~documents:(Near.documents near) in
  Store.nearest w.txn ~records ~at_once ?ending:(Option.map tell look) way centre

(* A 2dsphere index has read every shape in its fields. *)
let read_by (s : Catalog.index Plan.scan) =
  match s.source with
  | Entries { spec = { kind = Sphere; fields; _ }; _ } -> List.filter_map (fun (f : Key.field) -> if f.is_place then Some f.name else None) fields
  | _ -> []

let test { plan; _ } selector =
  if plan.exact then None
  else
    let names = match List.map read_by plan.scans with [] -> [] | first :: others -> List.filter (fun name -> List.for_all (List.mem name) others) first in
    Some (Raw.test (Matcher.vouched names selector))

let by_key { look; _ } ~found = if found then Option.iter (fun look -> Effort.read look [| 1 |] ~documents:1) look
let matched { look; _ } n = Option.iter (fun look -> Effort.matched look n) look
