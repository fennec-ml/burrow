open Query

let at_once = 256

(* what C is not sure about; a document can take long, so others go on after each *)
let matches w selector =
  let decode = Raw.decode ?only:(Matcher.fields selector) in
  fun (raw : Raw.t) -> raw.sure || begin Catalog.keep_pace w; Matcher.matches selector (decode raw) end

(* ---- the documents bit by bit ---------------------------------------------------------------------- *)

(* [next] gives those that match, no more than so many, and can give none before the end. [pass] is there if nobody has to look at them, and
   [far], which says how far one of them is, if they come from near to far. *)
type source = {
  next : int -> Raw.t list;
  pass : (int -> int) option;
  far : (Raw.t -> float) option;
  at_end : unit -> bool;
  documents : unit -> int;
  close : unit -> unit;
}

let scanning (w : _ Catalog.work) records selector ~wanted (way : Way.t) =
  let matches = matches w selector and test = Way.test way selector in
  let scan, close = Way.scan w records way ~at_once:(min at_once wanted) in
  { next = (fun most -> let batch = Scan.next scan test ~most in if way.plan.exact then batch else List.filter matches batch);
    pass = (if way.plan.exact then Some (fun most -> Scan.skip scan ~most) else None);
    far = None;
    at_end = (fun () -> Scan.at_end scan);
    documents = (fun () -> Scan.documents scan);
    close }

(* If nobody knows how many are wanted, it begins with a few. *)
let nearing (w : _ Catalog.work) records (near : Matcher.near) ~wanted ?behind way (n : _ Plan.nearest) =
  let path = Path.parse near.field and matches = matches w near.others and from = Matcher.distance near in
  let distance raw = from (Raw.decode ~only:[ path.name ] raw) in
  let measure raw = if matches raw then let d = distance raw in if Geo.is_in_range near.centre d then Some d else None else None in
  let search, close = Way.nearest w records ~at_once:(min at_once wanted) ?behind way n near.centre in
  let most = ref (if wanted <= at_once then wanted else 32) in
  let next wanted =
    let found = Near.next search ~path ~certain:n.certain ~others:(Raw.test near.others) ~most:(min wanted !most) ~measure in
    most := min at_once (2 * !most);
    found
  in
  { next; pass = None; far = Some (Near.far search ~path ~distance); at_end = (fun () -> Near.at_end search); documents = (fun () -> Near.documents search); close }

let source w records selector ~wanted ?behind (way : Way.t) =
  let source =
    match (way.plan.nearest, Matcher.near selector) with
    | Some nearest, Some near -> nearing w records near ~wanted ?behind way nearest
    | _ -> scanning w records selector ~wanted way
  in
  let counted n = Way.matched way n; n in
  if way.look = None then source
  else
    { source with
      next = (fun most -> let batch = source.next most in ignore (counted (List.length batch)); batch);
      pass = Option.map (fun pass most -> counted (pass most)) source.pass }

let rec drop skip = function _ :: rest when skip > 0 -> drop (skip - 1) rest | batch -> (batch, skip)

(* The documents that match, [limit] of them but for the first [skip], in batches of no more than [at_once]. *)
let matching (w : _ Catalog.work) records selector ?(skip = 0) ?(limit = max_int) ?(at_once = at_once) (way : Way.t) : Raw.t list Seq.t =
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
    fun () -> go (source w records selector ~wanted:(Num.sum skip limit) way) skip limit ()

(* The first of them, if they are among so many documents. The source stays open. *)
let soon (w : _ Catalog.work) s ~skip ~limit ~most =
  let rec go left found =
    Catalog.keep_pace w;
    if left = 0 || s.at_end () then Some (fst (drop skip (List.concat (List.rev found))))
    else if s.documents () > most then None
    else let batch = s.next left in go (left - List.length batch) (batch :: found)
  in
  go (Num.sum skip limit) []

(* the same, for who wants no more of it *)
let only_soon w records selector way ~skip ~limit ~most =
  let source = source w records selector ~wanted:(Num.sum skip limit) way in
  let found = soon w source ~skip ~limit ~most in
  source.close ();
  found

(* all of them, in another order *)
let sorted (w : _ Catalog.work) records selector order ~skip ~limit way : Raw.t list Seq.t =
 fun () ->
  let matches = matches w selector and test = Way.test way selector in
  let only = List.map (fun (name, _) -> Path.top name) (Sorter.fields order) in
  let encoded (v, down) = let e = Key_codec.encode v in if down then Key_codec.complement e else e in
  let key raw = String.concat "" (List.map encoded (Sorter.keys order (Raw.decode ~only raw))) in
  let scan, close_scan = Way.scan w records way in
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

let planned choose ?(now = max_int) w c records (q : Observer.query) =
  choose w c records q.selector q.order ~reading:true ~wanted:(Int.min now (Observer.wanted q))

let way ?now w c records q = planned Way.choose ?now w c records q

(* from near to far, where no index gives them so *)
let by_distance ?most w records (q : Observer.query) near way =
  let distance = Matcher.distance near and decode = Raw.decode ?only:(Matcher.fields q.selector) in
  let nearest = Best.make (Observer.wanted q) (fun (a, _) (b, _) -> Float.compare a b) in
  let add raw = Best.add nearest (distance (decode raw), raw) in
  Seq.iter (List.iter add) (limited_to (if q.limit = 0 then most else None) (matching w records q.selector way));
  Seq.return (List.of_seq (Seq.drop q.skip (Seq.map snd (List.to_seq (Best.list nearest)))))

let is_text (q : Observer.query) = Option.is_some (Matcher.text q.selector)

let without_texts name = Refused.refuse 27 "text index required for $text query (no such collection '%s')" name

(* The documents, if there are any. For a [$text] there has to be an index, and what this transaction has written of texts in it. *)
let table w (c : Catalog.collection) q =
  let table = Catalog.table w c in
  if is_text q then begin
    if table = None then without_texts c.name;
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
         match only_soon w records q.selector way ~skip:q.skip ~limit ~most:enough with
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

let with_score ?only =
  let decode = Raw.decode ?only in
  fun ?score raw -> Scored.put score (decode raw)

let project ?(scored = false) (q : Observer.query) =
  let decode = Raw.decode ?only:(if Projection.positional q.projection then None else Projection.fields q.projection) and show = Observer.project q in
  if q.scored then fun ?score raw -> let doc = Scored.put score (decode raw) in if scored then Scored.carry doc (show doc) else show doc
  else if Projection.positional q.projection then fun ?score:_ raw -> show (decode raw)
  else if Projection.picks q.projection then fun ?score:_ raw -> decode raw
  else fun ?score:_ raw -> Projection.apply q.projection (decode raw)

(* ---- in parts --------------------------------------------------------------------------------------------- *)

(* Behind this key of the collection, or of the index that the plan reads, or from the beginning if it is empty, with what is still to be
   skipped and how many more are wanted. The plan is good for an index with these arrays. *)
type place = { plan : Way.plan; arrays : int list; key : string; skip : int; left : int }

(* By this index from near to far, behind the document that is so far away and has this key. *)
type farther = { index : string; behind : float * string; left : int }
type rest = After of place | Farther of farther | Keys of string list | Texts of Text_reader.rest

(* Whether the documents come as they lie in the collection, or in an index of which the plan reads one entry of each. Then the last one
   tells where to go on, and their number does not matter. *)
let as_they_lie (q : Observer.query) (plan : Way.plan) =
  match plan with
  | { scans = [ { runs = [ _ ]; once = false; _ } ]; sorted; instead = None; _ } -> (sorted || Sorter.fields q.order = []) && Matcher.near q.selector = None
  | _ -> false

let index_of (plan : Way.plan) = match plan.scans with [ { source = Entries index; _ } ] -> Some index | _ -> None

let is_in (range : Plan.range) key = String.compare range.lo key <= 0 && Option.fold ~none:true ~some:(fun hi -> String.compare key hi < 0) range.hi

(* Where such a plan comes upon the document. With arrays it can have other entries too, where the plan does not look. *)
let place_in (plan : Way.plan) =
  match plan.scans with
  | [ { source = Entries index; runs; backwards; _ } ] ->
    let decode = Raw.decode ?only:(Key.reads index.spec) and ranges = List.concat_map Plan.all_ranges runs in
    fun raw ->
      let entries = List.map (fun key -> key ^ Raw.key raw) (Index.entries index.spec (decode raw)).keys in
      List.find_opt (fun entry -> List.exists (fun range -> is_in range entry) ranges) (if backwards then List.rev entries else entries)
  | _ -> fun raw -> Some (Raw.key raw)

(* With as many arrays as there were. Another one can have its number and its name by now. *)
let is_there w (c : Catalog.collection) (index : Catalog.index) ~arrays =
  let what (i : Catalog.index) = Bson.doc (Key.description i.spec) in
  let same (other : Catalog.index) = other.number = index.number && (other.spec == index.spec || Bson.equal (what other) (what index)) in
  List.exists (fun (other : Catalog.index) -> same other && Catalog.usable w other && List.equal Int.equal other.arrays arrays) c.indexes

let behind key plan =
  let there (s : _ Plan.scan) : Plan.range = if s.backwards then { lo = ""; hi = Some key } else { lo = key ^ "\000"; hi = None } in
  if key = "" then plan else Plan.within there plan

(* Whether there is more behind the last one is not looked for: that could take long. *)
let take ~docs ~bytes ~give ~size batches =
  let rec go n used taken batch batches =
    match batch with
    | _ when n = docs -> (List.rev taken, Some (Seq.cons batch batches))
    | [] -> ( match batches () with Seq.Nil -> (List.rev taken, None) | Cons (batch, batches) -> go n used taken batch batches)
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
let lying (w : _ Catalog.work) c records (q : Observer.query) ~tail ~writing ~docs ~take ~look place =
  if index_of place.plan = None && not writing then check_place w c records ~tail place.key;
  let at_once = if place.skip > 0 then at_once else Int.min docs at_once in
  let taken, more = take (matching w records q.selector { Way.plan = behind place.key place.plan; look } ~skip:place.skip ~limit:place.left ~at_once) in
  let left = if place.left = max_int then max_int else place.left - List.length taken in
  let from key = Some (After { place with key; skip = 0; left }) in
  match if more = None && tail then Store.first ~rev:true w.txn records else None with
  | None -> (taken, if more = None || left = 0 then None else from (Option.get (place_in place.plan (last taken))))
  | Some _ when taken = [] && place.skip > 0 -> ([], Some (After place))
  | Some newest -> (taken, from (Raw.key newest))

(* What is near, and where that ends: so many documents, if they are found among so many. *)
let approaching (w : _ Catalog.work) records (q : Observer.query) ?behind (way : Way.t) ~skip ~left ~docs ~most ~take =
  let now = Int.min docs left in
  let source = source w records q.selector ~wanted:(Num.sum skip now) ?behind way in
  let part found =
    let taken, more = take (Seq.return found) in
    let left = if left = max_int then left else left - List.length taken in
    match (source.far, way.plan.nearest) with
    | Some far, Some { index; _ } when more <> None && left > 0 ->
      let last = last taken in
      (taken, Some (Farther { index = index.spec.name; behind = (far last, Raw.key last); left }))
    | _ -> (taken, None)
  in
  let part = Option.map part (soon w source ~skip ~limit:now ~most) in
  source.close ();
  part

(* The keys of those that come behind this place, if its index is gone meanwhile, or has got arrays. *)
let remaining w c records (q : Observer.query) { plan; key; left; _ } =
  let backwards = List.exists (fun (s : _ Plan.scan) -> s.backwards) plan.scans and place_in = place_in plan in
  let is_behind place = if backwards then String.compare place key < 0 else String.compare place key > 0 in
  let placed raw = match place_in raw with Some place when is_behind place -> Some (place, Raw.key raw) | _ -> None in
  let all = matching w records q.selector (Way.choose w c records q.selector Sorter.none ~reading:true ~wanted:max_int) in
  let found = List.sort (fun (a, _) (b, _) -> if backwards then String.compare b a else String.compare a b) (List.concat_map (List.filter_map placed) (List.of_seq all)) in
  List.map snd (List.filteri (fun i _ -> i < left) found)

let next ?most ?(tail = false) ?(writing = false) (w : _ Catalog.work) c (q : Observer.query) ~from ~docs ~bytes ~(give : ?score:float -> Raw.t -> 'a) ~size =
  (* what a [$text] has found knows itself how to go on *)
  let texts_of found =
    let taken, more = take ~docs ~bytes ~give:(fun (it : Text_reader.found) -> give ?score:it.score it.raw) ~size (one_by_one found) in
    let rest = if more = None then None else Text_reader.rest (last taken) in
    (List.map (fun ((it : Text_reader.found), shown) -> (it.raw, shown)) taken, Option.map (fun rest -> Texts rest) rest)
  in
  let take batches = take ~docs ~bytes ~give:(fun raw -> give raw) ~size batches in
  let keys taken = function [] -> (taken, None) | keys -> (taken, Some (Keys keys)) in
  (* without those that are gone, or do not match any more *)
  let these records all =
    let matches = matches w q.selector in
    let still key = match Store.find w.txn records key with Some raw when matches { raw with sure = false } -> [ raw ] | _ -> [] in
    let taken, more = take (Seq.map still (List.to_seq all)) in
    Option.iter (fun effort -> Effort.fetched effort (List.length taken)) w.effort;
    keys taken (if more = None then [] else after (Raw.key (last taken)) all)
  in
  let taken, rest =
    match (table w c q, from) with
    | None, _ -> ([], None)
    | Some records, Some (Texts rest) -> texts_of (Text_reader.go_on w c records rest)
    | Some records, None when is_text q -> texts_of (texts w c records q (way w c records q))
    | Some records, None -> (
      let left = if q.limit = 0 then max_int else q.limit in
      let way = way w c records q ~now:(if Matcher.near q.selector = None then max_int else Num.sum q.skip docs) in
      (* of the others only the keys are kept *)
      let all way =
        let taken, more = take (follow ?most w c records q way) in
        keys taken (match more with None -> [] | Some more -> List.concat_map (List.map Raw.key) (List.of_seq more))
      in
      match way.plan with
      | { nearest = Some _; instead; _ } when not writing -> (
        match approaching w records q way ~skip:q.skip ~left ~docs ~most:(Option.fold ~none:max_int ~some:fst instead) ~take with
        | Some part -> part
        | None -> all (Way.instead w way (snd (Option.get instead))))
      | plan when tail || (as_they_lie q plan && not (writing && index_of plan <> None)) ->
        let arrays = Option.fold ~none:[] ~some:(fun (index : Catalog.index) -> index.arrays) (index_of plan) in
        lying w c records q ~tail ~writing ~docs ~take ~look:way.look { plan; arrays; key = ""; skip = q.skip; left }
      | _ -> all way)
    | Some records, Some (Farther { index; behind; left }) ->
      Option.get (approaching w records q ~behind (Way.toward w c records ~index q.selector) ~skip:0 ~left ~docs ~most:max_int ~take)
    | Some records, Some (After place) when Option.fold ~none:true ~some:(is_there w c ~arrays:place.arrays) (index_of place.plan) ->
      lying w c records q ~tail ~writing ~docs ~take ~look:(Way.again w c place.plan).look place
    | Some records, Some (After place) -> these records (remaining w c records q place)
    | Some records, Some (Keys all) -> these records all
  in
  (List.map snd taken, rest)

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
    let scan, close = Way.scan w records way and test = Way.test way selector and matches = matches w selector in
    let rec go n =
      Catalog.keep_pace w;
      if n >= most || Scan.at_end scan then (close (); Way.matched way n; min n most)
      else if way.plan.exact then go (n + Scan.skip scan ~most:(most - n))
      else
        let sure, others = Scan.count scan test in
        go (n + sure + List.length (List.filter matches others))
    in
    go 0

(* The entries of one key lie side by side, and each has the key first and then where its document lies. *)
let alike (w : _ Catalog.work) c (index : Catalog.index) ~bytes =
  let left = ref bytes and groups = ref [] in
  let id place =
    let found = Option.bind (Catalog.table w c) (fun records -> Store.find w.txn records place) in
    let it = Option.fold ~none:(Bson.Document []) ~some:(Raw.decode ~only:[ "_id" ]) found in
    left := !left - Codec.length it;
    Option.value ~default:Bson.Null (Bson.get it "_id")
  in
  let close ids = if ids <> [] then groups := List.rev ids :: !groups in
  let rec go key first ids entries =
    match entries () with
    | Seq.Nil -> close ids; true
    | Cons _ when !left <= 0 -> close ids; false
    | Cons ((entry, place), rest) ->
      Catalog.keep_pace w;
      let its = String.sub entry 0 (String.length entry - String.length place) in
      if not (String.equal its key) then (close ids; go its place [] rest)
      else go key first (id place :: (if ids = [] then [ id first ] else ids)) rest
  in
  let all = go "" "" [] (Store.entries_of w.txn (Catalog.to_read w index) Store.everything) in
  (List.rev !groups, all)

let all_matching w c ?limit selector = found w c (Observer.matching ?limit selector)

(* where the documents lie; [None] if one of them has something that only OCaml knows *)
let grouped (w : _ Catalog.work) ?collation by batches ~give =
  let group = Group.create ?collation by in
  let close = Store.hold w.txn (fun () -> Group.close group) in
  let found = if Seq.for_all (Group.add group) batches then Some (give (Group.result group)) else None in
  close ();
  found

(* One after the other, so that most are gone before the next batch comes. *)
let decoded ?only batches = let decode = Raw.decode ?only in Seq.concat_map (fun batch -> Seq.map decode (List.to_seq batch)) batches

(* with their scores, if somebody asks for them *)
let documents ?only w c (q : Observer.query) =
  match table w c q with
  | Some records when q.scored ->
    let with_score = with_score ?only in
    Seq.map (fun (it : Text_reader.found) -> with_score ?score:it.score it.raw) (texts w c records q (way w c records q))
  | _ -> decoded ?only (found w c q)

(* the documents that match, or only one for each value of the field if an index leads from one value to the next *)
let one_of_each (w : _ Catalog.work) c ?collation selector key =
  let plan = Option.bind (Catalog.table w c) (fun records -> Option.map (fun plan -> (records, plan)) (Way.one_of_each w c records ?collation selector key)) in
  match plan with
  | Some (records, ({ instead = Some (enough, other); _ } as plan)) -> (
    let way = Way.again w c plan in
    let null = Matcher.both selector (Matcher.compile (Bson.doc [ (key, Bson.doc [ ("$type", Bson.str "null") ]) ])) in
    let with_null () = only_soon w records null (Way.choose w c records null Sorter.none ~reading:true ~wanted:1) ~skip:0 ~limit:1 ~most:enough in
    let some = Option.bind (only_soon w records selector way ~skip:0 ~limit:max_int ~most:enough) (fun some -> Option.map (List.append some) (with_null ())) in
    match some with
    | Some found -> Seq.return found
    | None -> matching w records selector (Way.instead w way other))
  | _ -> all_matching w c selector

(* there can be as many as documents *)
let in_order w ?collation values =
  let compared = ref 0 in
  let compare (a, _) (b, _) =
    incr compared;
    if !compared land 1023 = 0 then Catalog.keep_pace w;
    Bson.compare a b
  in
  List.map snd (List.sort compare (List.of_seq (Seq.map (fun v -> (Collation.value collation v, v)) values)))

let distinct w c ?collation selector key =
  let path = Distinct.path key in
  match grouped w ?collation (Values path) (one_of_each w c ?collation selector key) ~give:(in_order w ?collation) with
  | Some values -> values
  | None ->
    let batches = one_of_each w c ?collation selector key in
    Distinct.values ?collation path (decoded ~only:[ path.name ] batches)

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

(* whether some index has each value of a field, as the collation has them *)
let is_led_to w (c : Catalog.collection) ?collation field =
  let leads (spec : Key.spec) =
    match spec with
    | { kind = Ordered; partial = None; sparse = false; hidden = false; fields = first :: _; _ } ->
      String.equal first.name field && Collation.same spec.collation collation
    | _ -> false
  in
  List.exists leads (Key.id_in c.collation :: indexes w c)

(* the first stages as a query of the collection *)
let first ~vars ?(sort = Bson.Document []) (find : Aggregate.find) =
  let sort = if find.sort = Bson.Document [] then sort else find.sort in
  Observer.query ~vars (Backend.query ~selector:find.selector ~sort ~skip:find.skip ?limit:find.limit ())

(* One collation is for all that is read, whatever the other collections have. *)
let rec aggregate_over ?most ~(vars : Vars.t) ?into (w : _ Catalog.work) catalog docs pipeline =
  (* nothing may be written once it reads *)
  Catalog.write_texts w;
  let vars = { Vars.none with collation = vars.collation; said = true } in
  let other name = Option.map (fun c -> ignore (Views.vars (Catalog.kind w c) c vars); Views.below catalog w c) (Catalog.existing ~within:w catalog name) in
  let read ?only name selector =
    let q = Observer.query ~vars (Backend.query ~selector ()) in
    let is_near = Option.is_some (Matcher.near q.selector) in
    match other name with
    | None -> if is_near then Nearby.no_collection name else if is_text q then without_texts name else Seq.empty
    | Some (c, []) -> documents ?only w c { q with scored = is_text q }
    | Some _ when is_near -> Nearby.not_first ()
    | Some (c, stages) ->
      let pipeline = Aggregate.compile ~vars ~indexes:(indexes w c) (stages @ [ Bson.doc [ ("$match", selector) ] ]) in
      List.to_seq (aggregate ?most ~vars w catalog c pipeline)
  in
  let indexes name = match other name with None -> Nearby.no_collection name | Some (c, []) -> indexes w c | Some _ -> Nearby.not_first () in
  let at_once name ~field = match other name with Some (c, []) when is_led_to w c ?collation:vars.collation field -> 256 | _ -> 4096 in
  Aggregate.run ?most ?pace:w.pace ~read ~indexes ~at_once ?into pipeline docs

and aggregate ?most ~vars ?sort ?into (w : _ Catalog.work) catalog c pipeline =
  Catalog.write_texts w;
  if Aggregate.is_near pipeline && Catalog.table w c = None then Nearby.no_collection c.name;
  let find, rest = Aggregate.split pipeline in
  let rest = Option.fold ~none:rest ~some:(fun effort -> Effort.through effort rest) w.effort in
  let q = first ~vars ?sort find in
  let q = { q with scored = q.scored || Aggregate.scored rest } in
  let run stages docs = aggregate_over ?most ~vars ?into w catalog docs stages in
  let came_together n = Option.iter (fun effort -> Effort.together effort n) w.effort in
  match Aggregate.counting rest with
  | Some (counted, after) when Matcher.near q.selector = None && Sorter.takes_all q.order ->
    let n = Int.max 0 (count w c ~most:(Observer.wanted q) q.selector - q.skip) in
    came_together n;
    run after (List.to_seq (counted n))
  | _ -> (
    let arrived = ref 0 in
    let arriving () = Seq.map (fun batch -> if w.effort <> None then arrived := !arrived + List.length batch; batch) (found w c q) in
    let grouped (by, after) = grouped w ?collation:vars.collation (Fields by) (arriving ()) ~give:(run after) in
    match Option.bind (Aggregate.grouping rest) grouped with
    | Some docs -> came_together !arrived; docs
    | None -> run rest (documents ?only:(Aggregate.fields rest) w c q))

let plan w c ?distinct (q : Observer.query) =
  let of_ records =
    let one_of_each = Option.bind distinct (Way.one_of_each w c records ?collation:q.collation q.selector) in
    Way.shown (match one_of_each with Some plan -> plan | None -> planned Way.plan w c records q)
  in
  Option.map of_ (table w c q)

let explain w c q =
  match table w c q with
  | None -> Bson.doc [ ("stage", Bson.str "EOF") ]
  | Some records -> Way.explain w c records (planned Way.plan w c records q)
