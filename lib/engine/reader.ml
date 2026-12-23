open Query

let on_scan : (string -> selector:Bson.t -> unit) ref = ref (fun _ ~selector:_ -> ())

type found = { key : string; encoded : string; mutable decoded : Bson.t option }

let found key encoded = { key; encoded; decoded = None }
let encoded f = f.encoded

let document f =
  match f.decoded with
  | Some d -> d
  | None ->
    let d = Codec.decode f.encoded in
    f.decoded <- Some d;
    d

(* only some of its fields, if the document has not been decoded for another reason *)
let part names f =
  match (f.decoded, names) with
  | Some d, _ -> d
  | None, Some names -> Codec.decode_fields names f.encoded
  | None, None -> document f

(* ---- scans ------------------------------------------------------------------------------------ *)

let table (scan : Plan.scan) records = match scan.source with Records -> records | Entries i -> i.table

let rec merge ~before (streams : ((string * string) * int * (string * string) Seq.t) list) () =
  match streams with
  | [] -> Seq.Nil
  | first :: rest ->
    let entry, prefix, next = List.fold_left (fun a b -> if before b a then b else a) first rest in
    let others = List.filter (fun (e, _, _) -> e != entry) streams in
    Seq.Cons (entry, fun () -> merge ~before (match next () with Seq.Nil -> others | Cons (e, next) -> (e, prefix, next) :: others) ())

(* how the rest of two keys compares, each behind its own prefix *)
let compare_behind (a, i) (b, j) =
  let n = String.length a - i and m = String.length b - j in
  let rec go k =
    if k = n || k = m then Int.compare n m
    else match Char.compare (String.unsafe_get a (i + k)) (String.unsafe_get b (j + k)) with 0 -> go (k + 1) | c -> c
  in
  go 0

let entries txn records (scan : Plan.scan) =
  let rev = scan.backwards in
  let run (r : Plan.run) = Seq.concat_map (Store.scan txn (table scan records) ~rev) (List.to_seq r.ranges) in
  match scan.runs with
  | [ r ] -> run r
  | runs ->
    let started = List.filter_map (fun (r : Plan.run) -> match run r () with Seq.Nil -> None | Cons (e, next) -> Some (e, r.prefix, next)) runs in
    let before ((a, _), i, _) ((b, _), j, _) = let c = compare_behind (a, i) (b, j) in if rev then c > 0 else c < 0 in
    merge ~before started

let once ids =
  let seen = Hashtbl.create 64 in
  Seq.filter (fun id -> (not (Hashtbl.mem seen id)) && (Hashtbl.add seen id (); true)) ids

let documents (w : _ Catalog.work) records (plan : Plan.t) =
  let txn = w.txn in
  let fetch ids = Seq.filter_map (fun id -> Option.map (found id) (Store.get txn records id)) ids in
  let docs =
    match plan.scans with
    | [ ({ source = Records; _ } as s) ] -> (
      match Plan.one_id s with
      | Some key -> fetch (Seq.return key)
      | None -> Seq.map (fun (id, doc) -> found id doc) (entries txn records s))
    | [ ({ source = Entries i; _ } as s) ] ->
      let ids = Seq.map snd (entries txn records s) in
      fetch (if i.multikey then once ids else ids)
    | scans ->
      let ids (s : Plan.scan) = Seq.map (match s.source with Records -> fst | Entries _ -> snd) (entries txn records s) in
      fetch (once (Seq.concat_map ids (List.to_seq scans)))
  in
  match w.pace with None -> docs | Some pace -> Seq.map (fun doc -> pace (); doc) docs

let counted txn records (scan : Plan.scan) ~most =
  let range n r = if n >= most then n else n + Store.count txn (table scan records) ~most:(most - n) r in
  List.fold_left (fun n (r : Plan.run) -> List.fold_left range n r.ranges) 0 scan.runs

let plan (w : _ Catalog.work) c records selector order ~limited = Plan.choose c selector order ~limited ~count:(counted w.txn records)

let told (c : Catalog.collection) selector (plan : Plan.t) =
  if plan.whole then !on_scan c.name ~selector:(Matcher.source selector);
  plan

let matching selector (plan : Plan.t) docs =
  if plan.exact then docs
  else
    let fields = Matcher.fields selector in
    Seq.filter (fun f -> Matcher.matches selector (part fields f)) docs

(* ---- queries ------------------------------------------------------------------------------------------ *)

let limited_to most docs =
  match most with
  | None -> docs
  | Some most ->
    let n = ref 0 in
    Seq.map (fun d -> incr n; if !n > most then Refused.refuse 292 "more than %d documents for one query" most; d) docs

let planned w c records (q : Observer.query) = told c q.selector (plan w c records q.selector q.order ~limited:(q.limit > 0))

let follow ?most (w : _ Catalog.work) records (q : Observer.query) (plan : Plan.t) =
  let docs = matching q.selector plan (documents w records plan) in
  let docs =
    match Matcher.nearest q.selector with
    | Some distance when Sorter.fields q.order = [] ->
      List.of_seq (Seq.map (fun f -> (distance (document f), f)) (limited_to most docs))
      |> List.stable_sort (fun (a, _) (b, _) -> Float.compare a b)
      |> List.to_seq |> Seq.map snd
    | _ when plan.sorted -> docs
    | _ ->
      let names = Some (List.map (fun (name, _) -> Path.top name) (Sorter.fields q.order)) in
      let limit = if q.limit = 0 then None else Some (q.skip + q.limit) in
      fun () -> List.to_seq (Sorter.sort_by ?limit q.order (part names) (if limit = None then limited_to most docs else docs)) ()
  in
  let docs = if q.skip = 0 then docs else Seq.drop q.skip docs in
  limited_to most (if q.limit = 0 then docs else Seq.take q.limit docs)

let find ?most w c q =
  match Catalog.table w c with None -> Seq.empty | Some records -> follow ?most w records q (planned w c records q)

let project (q : Observer.query) f =
  if Projection.positional q.projection then Observer.project q (document f)
  else Projection.apply q.projection (part (Projection.fields q.projection) f)

(* ---- in parts --------------------------------------------------------------------------------------------- *)

(* The plan stays good when indexes come and go, for it uses none. *)
type rest = After of Plan.t * string | Keys of string list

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
  { plan with scans = List.map scan plan.scans }

(* no more than so many documents and bytes, but one at least *)
let take ~docs ~bytes ~give ~size found =
  let rec go n used taken found =
    if n = docs then (List.rev taken, Some found)
    else
      match found () with
      | Seq.Nil -> (List.rev taken, None)
      | Cons (f, next) ->
        let x = give f in
        let used = used + size x in
        if n > 0 && used > bytes then (List.rev taken, Some (Seq.cons f next)) else go (n + 1) used ((f.key, x) :: taken) next
  in
  go 0 0 [] found

let rec after key = function k :: rest -> if String.equal k key then rest else after key rest | [] -> []

let next ?most (w : _ Catalog.work) c (q : Observer.query) ~from ~docs ~bytes ~give ~size =
  let take = take ~docs ~bytes ~give ~size in
  let last taken = fst (List.nth taken (List.length taken - 1)) in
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
        keys taken (match more with None -> [] | Some more -> List.of_seq (Seq.map (fun f -> f.key) more))
    | Some records, Some (After (plan, key)) ->
      let plan = behind key plan in
      lying plan (take (matching q.selector plan (documents w records plan)))
    | Some records, Some (Keys all) ->
      let there key = Option.map (found key) (Store.get w.txn records key) in
      let found = Seq.filter (fun f -> Matcher.matches q.selector (document f)) (Seq.filter_map there (List.to_seq all)) in
      let taken, more = take found in
      keys taken (if more = None then [] else after (last taken) all)
  in
  (List.map snd taken, rest)

let no_order = Sorter.compile (Bson.Document [])

let count (w : _ Catalog.work) c selector =
  match Catalog.table w c with
  | None -> 0
  | Some records ->
    if Matcher.is_all selector then Store.entries w.txn records
    else
      let plan = told c selector (plan w c records selector no_order ~limited:false) in
      match plan.scans with
      | [ scan ] when plan.exact -> counted w.txn records scan ~most:max_int
      | _ -> Seq.length (matching selector plan (documents w records plan))

let all_matching (w : _ Catalog.work) c selector =
  match Catalog.table w c with
  | None -> Seq.empty
  | Some records ->
    let plan = told c selector (plan w c records selector no_order ~limited:false) in
    matching selector plan (documents w records plan)

let distinct w c selector key =
  let path = Path.parse key and values = Fold.add_to_set () in
  Seq.iter
    (fun f -> Path.keys path (part (Some [ path.name ]) f) (function Some v when v != Path.empty -> values.add v | _ -> ()))
    (all_matching w c selector);
  match values.result () with Array l -> l | _ -> []

let get (w : _ Catalog.work) c id =
  Option.bind (Catalog.table w c) (fun records -> Option.map Codec.decode (Store.get w.txn records (Index.id id)))

let aggregate ?most ?vars (w : _ Catalog.work) catalog c stages =
  let read name selector =
    match Catalog.existing catalog name with
    | Some c -> Seq.map document (all_matching w c (Matcher.compile selector))
    | None -> Seq.empty
  in
  let head = Aggregate.split stages in
  let rest = Aggregate.compile ?vars ~read ?pace:w.pace head.rest in
  let q = Observer.query ?vars (Backend.query ~selector:head.selector ~sort:head.sort ~skip:head.skip ?limit:head.limit ()) in
  let reads = Aggregate.fields head.rest in
  List.of_seq (limited_to most (Aggregate.run rest (Seq.map (part reads) (find w c q))))

let explain w c (q : Observer.query) =
  match Catalog.table w c with
  | None -> Bson.doc [ ("stage", Bson.str "EOF") ]
  | Some records -> Plan.explain (plan w c records q.selector q.order ~limited:(q.limit > 0))
