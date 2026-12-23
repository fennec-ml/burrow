open Query

let at_once = 256

(* what C is not sure about; a document can take long, so others go on after each *)
let matches w selector =
  let only = Matcher.fields selector in
  fun (raw : Raw.t) -> raw.sure || begin Catalog.keep_pace w; Matcher.matches selector (Raw.decode ?only raw) end

let test selector (way : Way.t) = if way.plan.exact then None else Some (Matcher.test selector)

(* ---- the documents bit by bit ---------------------------------------------------------------------- *)

(* [next] gives those that match, no more than so many, and can give none before the end. [pass] is there if nobody has to look at them. *)
type source = { next : int -> Raw.t list; pass : (int -> int) option; at_end : unit -> bool; documents : unit -> int; close : unit -> unit }

let scanning (w : _ Catalog.work) records selector ~wanted (way : Way.t) =
  let matches = matches w selector and test = test selector way in
  let scan, close = Way.scan w.txn records way ~at_once:(min at_once wanted) in
  { next = (fun most -> let batch = Scan.next scan test ~most in if way.plan.exact then batch else List.filter matches batch);
    pass = (if way.plan.exact then Some (fun most -> Scan.skip scan ~most) else None);
    at_end = (fun () -> Scan.at_end scan);
    documents = (fun () -> Scan.documents scan);
    close }

(* If nobody knows how many are wanted, it begins with a few. *)
let nearing (w : _ Catalog.work) records (near : Matcher.near) ~wanted way (n : _ Plan.nearest) =
  let path = Path.parse near.field and matches = matches w near.others and distance = Matcher.distance near in
  let measure raw =
    if not (matches raw) then None
    else let d = distance (Raw.decode ~only:[ path.name ] raw) in if Geo.is_in_range near.centre d then Some d else None
  in
  let search, close = Way.nearest w.txn records ~at_once:(min at_once wanted) way n near.centre in
  let most = ref (if wanted <= at_once then wanted else 32) in
  let next wanted =
    let found = Near.next search ~path ~certain:n.certain ~others:(Matcher.test near.others) ~most:(min wanted !most) ~measure in
    most := min at_once (2 * !most);
    found
  in
  { next; pass = None; at_end = (fun () -> Near.at_end search); documents = (fun () -> Near.documents search); close }

let source w records selector ~wanted (way : Way.t) =
  let source =
    match (way.plan.nearest, Matcher.near selector) with
    | Some nearest, Some near -> nearing w records near ~wanted way nearest
    | _ -> scanning w records selector ~wanted way
  in
  let counted n = Way.matched way n; n in
  if way.look = None then source
  else
    { source with
      next = (fun most -> let batch = source.next most in ignore (counted (List.length batch)); batch);
      pass = Option.map (fun pass most -> counted (pass most)) source.pass }

let rec drop skip = function _ :: rest when skip > 0 -> drop (skip - 1) rest | batch -> (batch, skip)

(* The documents that match, [limit] of them but for the first [skip], in batches. *)
let matching (w : _ Catalog.work) records selector ?(skip = 0) ?(limit = max_int) (way : Way.t) : Raw.t list Seq.t =
  match Way.one_id way with
  | Some id -> (
    let found = Store.find w.txn records id in
    Way.by_key way ~found:(found <> None);
    match found with
    | Some raw when way.plan.exact || matches w selector { raw with sure = false } ->
      Way.matched way 1;
      if skip = 0 then Seq.return [ raw ] else Seq.empty
    | _ -> Seq.empty)
  | None ->
    let wanted = if limit > max_int - skip then max_int else skip + limit in
    let rec go s skip limit () =
      Catalog.keep_pace w;
      if limit = 0 || s.at_end () then (s.close (); Seq.Nil)
      else
        match s.pass with
        | Some pass when skip > 0 -> go s (skip - pass skip) limit ()
        | _ -> (
          match drop skip (s.next (if limit > at_once - skip then at_once else skip + limit)) with
          | [], skip -> go s skip limit ()
          | batch, _ -> Seq.Cons (batch, go s 0 (limit - List.length batch)))
    in
    fun () -> go (source w records selector ~wanted way) skip limit ()

(* The first of them, if they are among so many documents. *)
let soon (w : _ Catalog.work) records selector ~skip ~limit ~most way =
  let wanted = skip + limit in
  let s = source w records selector ~wanted way in
  let rec go left found =
    Catalog.keep_pace w;
    if left = 0 || s.at_end () then Some (List.of_seq (Seq.drop skip (List.to_seq (List.concat (List.rev found)))))
    else if s.documents () > most then None
    else let batch = s.next left in go (left - List.length batch) (batch :: found)
  in
  let found = go wanted [] in
  s.close ();
  found

(* the same, in another order *)
let sorted (w : _ Catalog.work) records selector order ~skip ~limit way : Raw.t list Seq.t =
 fun () ->
  let matches = matches w selector and test = test selector way in
  let only = List.map (fun (name, _) -> Path.top name) (Sorter.fields order) in
  let encoded (v, down) = let e = Key_codec.encode v in if down then Key_codec.complement e else e in
  let key raw = String.concat "" (List.map encoded (Sorter.keys order (Raw.decode ~only raw))) in
  let scan, close_scan = Way.scan w.txn records way in
  let sort = Sort.create ~skip ~limit in
  let close = Store.hold w.txn (fun () -> Sort.close sort) in
  while not (Scan.at_end scan) do
    Catalog.keep_pace w;
    List.iter (fun raw -> if matches raw then Sort.add sort raw ~key:(key raw)) (Sort.take sort scan test order)
  done;
  close_scan ();
  Way.matched way (Sort.taken sort);
  let rec go () =
    if Sort.at_end sort then (close (); Seq.Nil) else match Sort.next sort ~most:at_once with [] -> go () | batch -> Seq.Cons (batch, go)
  in
  go ()

(* ---- queries ------------------------------------------------------------------------------------------ *)

let limited_to most batches =
  match most with
  | None -> batches
  | Some most ->
    let n = ref 0 in
    Seq.map (fun batch -> n := !n + List.length batch; if !n > most then Refused.refuse 292 "more than %d documents for one query" most; batch) batches

let planned choose w c records (q : Observer.query) = choose w c records q.selector q.order ~reading:true ~wanted:(Observer.wanted q)
let way w c records q = planned Way.choose w c records q

(* from near to far, where no index gives them so *)
let by_distance ?most w records (q : Observer.query) near way =
  let distance = Matcher.distance near and only = Matcher.fields q.selector in
  let nearest = Best.make (Observer.wanted q) (fun (a, _) (b, _) -> Float.compare a b) in
  let add raw = Best.add nearest (distance (Raw.decode ?only raw), raw) in
  Seq.iter (List.iter add) (limited_to (if q.limit = 0 then most else None) (matching w records q.selector way));
  Seq.return (List.of_seq (Seq.drop q.skip (Seq.map snd (List.to_seq (Best.list nearest)))))

let is_text (q : Observer.query) = Option.is_some (Matcher.text q.selector)

(* The documents, if there are any. For a [$text] there has to be an index, and what this transaction has written of texts in it. *)
let table w (c : Catalog.collection) q =
  let table = Catalog.table w c in
  if is_text q then begin
    if table = None then Refused.refuse 27 "text index required for $text query (no such collection '%s')" c.name;
    Catalog.write_texts w
  end;
  table

let texts w c records q way = Text_reader.find w records way q ~others:(fun selector plan -> matching w records selector (Way.again w c plan))
let one_by_one found = Seq.map (fun it -> [ it ]) found

let rec follow ?most w c records (q : Observer.query) (way : Way.t) =
  let limit = if q.limit = 0 then max_int else q.limit and any_order = Sorter.fields q.order = [] in
  limited_to most
    (match Matcher.near q.selector with
     | _ when is_text q -> one_by_one (Seq.map (fun (found : Text_reader.found) -> found.raw) (texts w c records q way))
     | Some near when any_order && Option.is_none way.plan.nearest -> by_distance ?most w records q near way
     | _ when any_order || way.plan.sorted -> (
       match way.plan.instead with
       | None -> matching w records q.selector way ~skip:q.skip ~limit
       | Some (enough, other) -> (
         match soon w records q.selector way ~skip:q.skip ~limit ~most:enough with
         | Some found -> Seq.return found
         | None -> follow ?most w c records q (Way.instead w way other)))
     (* one more than there may be is enough to refuse *)
     | _ -> sorted w records q.selector q.order way ~skip:q.skip ~limit:(match most with Some most when most < limit -> most + 1 | _ -> limit))

let found ?most w c q = match table w c q with None -> Seq.empty | Some records -> follow ?most w c records q (way w c records q)
let given batches give = List.concat (List.of_seq (Seq.map (List.map give) batches))

let find ?most w c (q : Observer.query) ~(give : ?score:float -> Raw.t -> 'a) =
  match table w c q with
  | Some records when q.scored ->
    given (limited_to most (one_by_one (texts w c records q (way w c records q)))) (fun (found : Text_reader.found) -> give ?score:found.score found.raw)
  | _ -> given (found ?most w c q) (fun raw -> give raw)

let with_score ?only ?score raw = Option.fold ~none:Fun.id ~some:Scored.put score (Raw.decode ?only raw)

let project (q : Observer.query) ?score raw =
  if q.scored then Observer.project q (with_score ?score raw)
  else if Projection.positional q.projection then Observer.project q (Raw.decode raw)
  else Projection.apply q.projection (Raw.decode ?only:(Projection.fields q.projection) raw)

(* ---- in parts --------------------------------------------------------------------------------------------- *)

(* Behind the document with this key, or from the beginning if it is empty, as they lie in the collection, with what is still to be skipped
   and how many more are wanted. The plan stays good when indexes come and go, for it uses none. *)
type place = { plan : Way.plan; key : string; skip : int; left : int }
type rest = After of place | Keys of string list | Texts of Text_reader.rest

(* whether the documents come as they lie in the collection, so that their number does not matter *)
let as_they_lie (q : Observer.query) (plan : Way.plan) =
  match plan.scans with
  | [ { source = Records; runs = [ _ ]; _ } ] -> plan.sorted && q.skip = 0 && q.limit = 0 && Matcher.near q.selector = None
  | _ -> false

let behind key plan =
  let there (s : _ Plan.scan) : Plan.range = if s.backwards then { lo = ""; hi = Some key } else { lo = key ^ "\000"; hi = None } in
  if key = "" then plan else Plan.within there plan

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
let last taken = fst (List.nth taken (List.length taken - 1))

(* In a capped collection the oldest go, and with them perhaps some that were not read yet: that can only be known by the last one. *)
let check_place (w : _ Catalog.work) c records ~tail key =
  if key <> "" && (not (Place.by_id w c)) && Store.find w.txn records key = None then
    Refused.refuse 136 "CollectionScan died due to %s. Last seen record id: RecordId(%d)"
      (if tail then "failure to restore tailable cursor position" else "position in capped collection being deleted")
      (Place.number key)

(* From there on, and where that ends. One with a [tail] has no end: it goes on with what is written later. *)
let lying (w : _ Catalog.work) c records (q : Observer.query) ~tail ~take ~look place =
  check_place w c records ~tail place.key;
  let taken, more = take (matching w records q.selector { Way.plan = behind place.key place.plan; look } ~skip:place.skip ~limit:place.left) in
  let left = if place.left = max_int then max_int else place.left - List.length taken in
  let from key = Some (After { place with key; skip = 0; left }) in
  match if more = None && tail then Store.first ~rev:true w.txn records else None with
  | None -> (taken, if more = None then None else from (Raw.key (last taken)))
  | Some _ when taken = [] && place.skip > 0 -> ([], Some (After place))
  | Some newest -> (taken, from (Raw.key newest))

(* what a [$text] has found knows itself how to go on *)
let texts_of found ~take =
  let taken, more = take (one_by_one found) in
  (List.map snd taken, if more = None then None else Some (Texts (last taken).Text_reader.rest))

let next ?most ?(tail = false) (w : _ Catalog.work) c (q : Observer.query) ~from ~docs ~bytes ~(give : ?score:float -> Raw.t -> 'a) ~size =
  let take batches = take ~docs ~bytes ~give:(fun raw -> give raw) ~size batches
  and take_texts batches = take ~docs ~bytes ~give:(fun (it : Text_reader.found) -> give ?score:it.score it.raw) ~size batches in
  let given (taken, rest) = (List.map snd taken, rest) in
  let keys taken keys = given (taken, if keys = [] then None else Some (Keys keys)) in
  match (table w c q, from) with
  | None, _ -> ([], None)
  | Some records, Some (Texts rest) -> texts_of (Text_reader.go_on w c records rest) ~take:take_texts
  | Some records, None when is_text q -> texts_of (texts w c records q (way w c records q)) ~take:take_texts
  | Some records, None ->
    let way = way w c records q in
    let left = if q.limit = 0 then max_int else q.limit in
    if tail || as_they_lie q way.plan then given (lying w c records q ~tail ~take ~look:way.look { plan = way.plan; key = ""; skip = q.skip; left })
    else
      (* of the others only the keys are kept *)
      let taken, more = take (follow ?most w c records q way) in
      keys taken (match more with None -> [] | Some more -> List.concat_map (List.map Raw.key) (List.of_seq more))
  | Some records, Some (After place) -> given (lying w c records q ~tail ~take ~look:(Way.again w c place.plan).look place)
  | Some records, Some (Keys all) ->
    let matches = matches w q.selector in
    let still key = match Store.find w.txn records key with Some raw when matches { raw with sure = false } -> [ raw ] | _ -> [] in
    let taken, more = take (Seq.map still (List.to_seq all)) in
    Option.iter (fun effort -> Effort.fetched effort (List.length taken)) w.effort;
    keys taken (if more = None then [] else after (Raw.key (last taken)) all)

let count (w : _ Catalog.work) c ?(most = max_int) selector =
  let all = Observer.matching selector in
  match table w c all with
  | None -> 0
  | Some records when Matcher.is_all selector && w.hint = None -> min most (Store.entries w.txn records)
  | Some records when is_text all ->
    let way = way w c records all in
    let by_reading () = Seq.length (Seq.take most (texts w c records all way)) in
    Option.fold ~none:by_reading ~some:(fun n () -> min n most) (Text_reader.count w records way) ()
  | Some records ->
    let way = Way.choose w c records selector Sorter.none ~reading:false ~wanted:most in
    let scan, close = Way.scan w.txn records way and test = test selector way and matches = matches w selector in
    let rec go n =
      Catalog.keep_pace w;
      if n >= most || Scan.at_end scan then (close (); Way.matched way n; min n most)
      else if way.plan.exact then go (n + Scan.skip scan ~most:(most - n))
      else
        let sure, others = Scan.count scan test in
        go (n + sure + List.length (List.filter matches others))
    in
    go 0

let all_matching w c ?limit selector = found w c (Observer.matching ?limit selector)

(* where the documents lie; [None] if one of them has something that only OCaml knows *)
let grouped (w : _ Catalog.work) by batches ~give =
  let group = Group.create by in
  let close = Store.hold w.txn (fun () -> Group.close group) in
  let found = if Seq.for_all (Group.add group) batches then Some (give (Group.result group)) else None in
  close ();
  found

(* One after the other, so that most are gone before the next batch comes. *)
let decoded ?only batches = Seq.concat_map (fun batch -> Seq.map (Raw.decode ?only) (List.to_seq batch)) batches

(* with their scores, if somebody asks for them *)
let documents ?only w c (q : Observer.query) =
  match table w c q with
  | Some records when q.scored -> Seq.map (fun (it : Text_reader.found) -> with_score ?only ?score:it.score it.raw) (texts w c records q (way w c records q))
  | _ -> decoded ?only (found w c q)

let distinct w c selector key =
  let path = Distinct.path key in
  match grouped w (Values path) (all_matching w c selector) ~give:List.of_seq with
  | Some values -> List.sort Bson.compare values
  | None ->
    let batches = all_matching w c selector in
    Distinct.values path (decoded ~only:[ path.name ] batches)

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
  (* nothing may be written once it reads *)
  Catalog.write_texts w;
  let other name = Option.map (Views.below catalog w) (Catalog.existing ~within:w catalog name) in
  let read name selector =
    let q = Observer.query (Backend.query ~selector ()) in
    let is_near = Option.is_some (Matcher.near q.selector) in
    match other name with
    | None -> if is_near then no_collection name else Seq.empty
    | Some (c, []) -> documents w c { q with scored = is_text q }
    | Some _ when is_near -> Nearby.not_first ()
    | Some (c, stages) ->
      let pipeline = Aggregate.compile ~indexes:(indexes w c) (stages @ [ Bson.doc [ ("$match", selector) ] ]) in
      List.to_seq (aggregate ?most w catalog c pipeline)
  in
  let indexes name = match other name with None -> no_collection name | Some (c, []) -> indexes w c | Some _ -> Nearby.not_first () in
  Aggregate.run ?most ?pace:w.pace ~read ~indexes pipeline docs

and aggregate ?most ?vars ?sort (w : _ Catalog.work) catalog c pipeline =
  Catalog.write_texts w;
  if Aggregate.is_near pipeline && Catalog.table w c = None then no_collection c.name;
  let find, rest = Aggregate.split pipeline in
  let rest = Option.fold ~none:rest ~some:(fun effort -> Effort.through effort rest) w.effort in
  let q = first ?vars ?sort find in
  let q = { q with scored = q.scored || Aggregate.scored rest } in
  let run stages docs = aggregate_over ?most w catalog docs stages in
  let came_together n = Option.iter (fun effort -> Effort.together effort n) w.effort in
  match Aggregate.counting rest with
  | Some (counted, after) when Matcher.near q.selector = None ->
    let n = Int.max 0 (count w c ~most:(Observer.wanted q) q.selector - q.skip) in
    came_together n;
    run after (List.to_seq (counted n))
  | _ -> (
    let arrived = ref 0 in
    let arriving () = Seq.map (fun batch -> if w.effort <> None then arrived := !arrived + List.length batch; batch) (found w c q) in
    match Option.bind (Aggregate.grouping rest) (fun (by, after) -> grouped w (Fields by) (arriving ()) ~give:(run after)) with
    | Some docs -> came_together !arrived; docs
    | None -> run rest (documents ?only:(Aggregate.fields rest) w c q))

let plan w c q = Option.map (fun records -> Way.shown (planned Way.plan w c records q)) (table w c q)

let explain w c q =
  match table w c q with
  | None -> Bson.doc [ ("stage", Bson.str "EOF") ]
  | Some records -> Way.explain w c records (planned Way.plan w c records q)
