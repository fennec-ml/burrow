open Query

type plan = Catalog.index Plan.t
type t = { plan : plan; look : Effort.look option }

let on_scan : (string -> selector:Bson.t -> unit) ref = ref (fun _ ~selector:_ -> ())

(* ---- what there is to choose from ------------------------------------------------------------------ *)

let table w records (s : Catalog.index Plan.scan) = match s.source with Records -> records | Entries i -> Catalog.to_read w i

(* of many only some are looked at, which stand for the others *)
let some ~most l =
  let all = List.length l in
  if all <= most then l else List.filteri (fun i _ -> i mod (all / most) = 0) l

let of_many ~most count l =
  let some = some ~most l in
  let sum = List.fold_left (fun n it -> n + count it) 0 some in
  if List.compare_lengths l some = 0 then sum else sum * List.length l / List.length some

(* [$nin] leaves ranges with one value between them. They do not stand for each other: nearly everything can be behind the last value. So they are taken for
   one, and it is the values of which some stand for the others. *)
let value_between (a : Plan.range) (b : Plan.range) : Plan.range option =
  match a.hi with Some lo when Key_codec.successor lo = Some b.lo -> Some { lo; hi = Some b.lo } | _ -> None

let joined ranges =
  let add all (range : Plan.range) =
    match all with
    | [] -> [ (range, []) ]
    | (before, values) :: others -> (
      match value_between before range with
      | Some value -> ({ before with Plan.hi = range.hi }, value :: values) :: others
      | None -> (range, []) :: all)
  in
  List.fold_left add [] ranges

(* whether it has all of an [_id]: then there is one with this key at the most *)
let is_whole (scan : _ Plan.scan) (key : Plan.range) =
  match scan.source with
  | Records -> true
  | Entries (index : Catalog.index) -> List.compare_lengths (Scan.ends key.lo ~turned:(List.map (fun (f : Key.field) -> f.down) index.spec.fields @ [ false ])) index.spec.fields > 0

let estimate (w : _ Catalog.work) records scan =
  let scan = Index.fit scan in
  let table = table w records scan and ranges = List.concat_map Plan.all_ranges scan.runs and most = 16 in
  let count range = Store.estimate w.txn table range in
  let but ~most_values (range, values) = Int.max 0 (count range - if List.for_all (is_whole scan) values then List.length values else of_many ~most:most_values count values) in
  let is_apart a b = match value_between a b with Some value -> List.compare_length_with ranges most > 0 || is_whole scan value | None -> false in
  match (scan.source, if scan.backwards then List.rev ranges else ranges) with
  | Records, ranges when scan.points -> List.length ranges
  | _, (a :: b :: _ as ranges) when is_apart a b ->
    let all = joined ranges in
    of_many ~most (but ~most_values:(Int.max 1 (most / List.length all))) all
  | _, ranges -> of_many ~most count ranges

(* whether they go down, those first values by which it goes from group to group *)
let turns (s : Catalog.index Plan.scan) =
  match s.source with
  | Entries index when s.turns > 0 -> List.filteri (fun i _ -> i < s.turns) (List.map (fun (f : Key.field) -> f.down) index.spec.fields)
  | _ -> []

let group s entry =
  match List.rev (Scan.ends entry ~turned:(turns s)) with size :: _ as ends when List.length ends = s.turns -> String.sub entry 0 size | _ -> entry

let in_order (s : _ Plan.scan) a b =
  let c = match String.compare (group s a) (group s b) with 0 -> String.compare b a | c -> c in
  if s.backwards then -c else c

let run w records (s : _ Plan.scan) (r : Plan.run) : Scan.run =
  let index = match s.source with Records -> false | Entries _ -> true in
  (* in the range of an id there is room for one key *)
  let only ((r : Plan.range), inside) = ({ r with hi = Some (r.lo ^ "\000") }, inside) in
  { table = table w records s; index; prefix = r.prefix; ranges = (if s.points && not index then List.map only r.ranges else r.ranges); values = s.values;
    inside = Plan.asked_inside r s.values; turns = turns s }

let sort_key : _ Plan.scan list -> Scan.key option = function
  | [ { source = Entries (index : Catalog.index); sort_key = { places = _ :: _ as fields; is_whole; leads; before; steady }; _ } ] ->
    Some { turned = List.map (fun (f : Key.field) -> f.down) index.spec.fields; fields; is_whole; leads; before = (if steady then 0 else before) }
  | _ -> None

let part w records scans : Scan.part =
  { backwards = List.exists (fun (s : _ Plan.scan) -> s.backwards) scans;
    runs = List.concat_map (fun (s : _ Plan.scan) -> List.map (run w records s) s.runs) scans;
    certain = List.for_all (fun (s : _ Plan.scan) -> s.certain) scans;
    key = sort_key scans }

(* A few steps through the largest of its ranges stand for all of them. One inside of an area comes first: at the border of it few may be in it. *)
let tried (w : _ Catalog.work) records scan ~entries ~steps : Plan.reads =
  let all = List.concat_map (fun (r : Plan.run) -> List.map (fun range -> (r, range)) r.ranges) (Index.fit scan).runs in
  let inside, others = List.partition (fun (_, (_, inside)) -> inside) all and table = table w records scan in
  let largest = function
    | [ only ] -> Some only
    | ranges ->
      let larger found ((_, (range, _)) as it) =
        let size = Store.estimate w.txn table range in
        match found with Some (most, _) when most >= size -> found | _ -> if size > 0 then Some (size, it) else found
      in
      Option.map snd (List.fold_left larger None (some ~most:8 ranges))
  in
  match match largest inside with None -> largest others | found -> found with
  | None -> { read = entries; fit = entries }
  | Some (run, range) ->
    let how = { Scan.once = Never; each = 0; nulls = 0; whole = Index.whole (Entries ()) } in
    let only = { scan with runs = [ { run with ranges = [ range ] } ]; turns = 0 } in
    let trial, close = Store.scan w.txn ~records ~how ~at_once:0 [ part w records [ only ] ] in
    let { Scan.read; fit; all } = Scan.try_ trial ~steps in
    close ();
    let of_all n = Int.min entries (n * entries / Int.max 1 all) in
    { read = of_all read; fit = of_all fit }

(* See Plan.by_entries. If there is nothing to say, each is thought to be alone. *)
let alike (w : _ Catalog.work) (scan : Catalog.index Plan.scan) =
  let { Plan.before; steady; _ } = scan.sort_key in
  let first table (r : Plan.run) =
    match r.ranges with (range, _) :: _ -> Option.map fst (Seq.uncons (Store.entries_of w.txn table ~rev:scan.backwards ~most:1 range)) | [] -> None
  in
  match (scan.source, (Index.fit scan).runs) with
  | Entries index, run :: _ -> (
    let table = Catalog.to_read w index in
    match first table run with
    | Some (key, _) ->
      let ends = Scan.ends key ~turned:(List.map (fun (f : Key.field) -> f.down) index.spec.fields) in
      let same n = match List.nth_opt ends (n - 1) with Some size -> Store.estimate w.txn table (Plan.point (String.sub key 0 size)) | None -> 1 in
      ((if steady || before = 0 then max_int else same before), same (before + 1))
    | None -> (1, 1))
  | _ -> (1, 1)

let about (i : Catalog.index) : Plan.about = { spec = i.spec; arrays = i.arrays; cut = i.cut }

let costs : Plan.costs = { lying = 5; tested = 4; fetched = 20; asked = 2; placed = 0; compared = 3; sorted = 16 }

(* To open a bucket of a time series is more work than to come to it, on whichever way. *)
let opened = 100

let collection (w : _ Catalog.work) (c : Catalog.collection) records : _ Plan.collection =
  let by_id = Place.by_id w c and opened = if Option.is_some (Catalog.series w c) then opened else 0 in
  { collation = c.collation;
    indexes = List.filter (fun i -> Catalog.usable w i && Catalog.is_settled w i) c.indexes;
    insisted = false;
    about;
    on_path = Catalog.on_path w;
    by_id;
    long_ids = c.long_ids;
    ties_by_id = by_id;
    as_inserted = false;
    by_entries = Some (Plan.by_entries ~alike:(alike w));
    documents = Store.entries w.txn records;
    estimate = estimate w records;
    tried = tried w records;
    costs = { costs with lying = costs.lying + opened; fetched = costs.fetched + opened } }

(* ---- an index that somebody insists on ---------------------------------------------------------------- *)

(* or nothing for that of the ids, by which the documents lie *)
let named (w : _ Catalog.work) (c : Catalog.collection) (all : _ Plan.collection) name =
  let id_index = match Catalog.kind w c with Clustered { name; _ } -> name | _ -> Key.id.name in
  match List.find_opt (fun (i : Catalog.index) -> String.equal i.spec.name name && not i.spec.hidden) all.indexes with
  | None when not (all.by_id && String.equal name id_index) -> Refused.refuse 2 "hint provided does not correspond to an existing index"
  | found -> found

(* One of columns leads to no document, so they are taken as they lie. *)
let insisting (index : Catalog.index option) (all : _ Plan.collection) =
  match index with
  | Some i when i.spec.kind <> Columns -> { all with indexes = [ i ]; by_id = false; insisted = true }
  | _ -> { all with indexes = [] }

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
    if Matcher.has_text selector then Refused.refuse 2 "text and hint not allowed in same query";
    let index = named w c all index in
    if min = None && max = None then choose (insisting index all)
    else
      let range = from_key_to_key c index hint and usual = choose (insisting index all) in
      (match index with
      (* The entry by which a document with an array is there does not say whether its others meet the filter, nor where it comes in an order. *)
      | Some i when List.exists (( <> ) 0) i.arrays ->
        { (Plan.of_scan { (Plan.scan (Plan.Entries i) [ Plan.run [ range ] ]) with once = true }) with sorted = Sorter.fields order = [] }
      | _ -> { (Plan.within (fun _ -> [ range ]) usual) with whole = false })
  | _ -> choose all

let one_of_each (w : _ Catalog.work) (c : Catalog.collection) records ?collation ?most selector one ~other =
  let all = collection w c records in
  let all = match w.hint with Some { on; index; _ } when String.equal on c.name -> insisting (named w c all index) all | _ -> all in
  Option.map Index.fitting (Plan.one_of_each all ?collation ?most selector one ~other)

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
let to_read ?wanted w c records plan = Plan.to_read ?wanted (collection w c records) plan
let expected w records (plan : plan) = List.fold_left (fun n scan -> n + estimate w records scan) 0 plan.scans

type weight = { found : int Lazy.t; takes : int Lazy.t }

let weight ?wanted w c records plan = { found = lazy (expected w records plan); takes = lazy (to_read ?wanted w c records plan) }

(* ---- following ---------------------------------------------------------------------------------------- *)

let one_id way =
  match way.plan.scans with [ { source = Records; points = true; runs = [ { ranges = [ ({ lo; _ }, _) ]; _ } ]; _ } ] -> Some lo | _ -> None

(* where there is nothing to look at the documents for, no key was cut *)
let whole (plan : plan) = if plan.exact then max_int else Index.whole (Entries ())

let scan (w : _ Catalog.work) records ?at_once ({ plan; look } : t) =
  let parts = if plan.merged then [ plan.scans ] else List.map (fun s -> [ s ]) plan.scans in
  let once : Scan.once =
    match plan.scans with
    | scans when not (List.exists (fun (s : _ Plan.scan) -> s.once) scans) -> Never
    | [ { source = Entries _; _ } ] -> If_several
    | _ -> Always
  in
  let tell look scan = Effort.read look (Scan.passed scan) ~documents:(Scan.documents scan) in
  Store.scan w.txn ~records ~how:{ once; each = plan.each; nulls = plan.nulls; whole = whole plan } ?at_once ?ending:(Option.map tell look) (List.map (part w records) parts)

let nearest (w : _ Catalog.work) records ~at_once ?behind { look; _ } (n : Catalog.index Plan.nearest) centre =
  let way : Near.way =
    { table = Catalog.to_read w n.index; begins = n.begins; values = n.beside; frame = n.frame; points = n.points;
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

let passed { look; _ } n ~documents = Option.iter (fun look -> Effort.read look [| n |] ~documents) look
let by_key way ~found = if found then passed way 1 ~documents:1
let fetched { look; _ } n = Option.iter (fun look -> Effort.read look [||] ~documents:n) look
let asked_again { look; _ } n = Option.iter (fun look -> Effort.again look n) look
let matched { look; _ } n = Option.iter (fun look -> Effort.matched look n) look
