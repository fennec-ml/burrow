open Query

let at_once = 256

(* what C is not sure about, which most often is none; a document can take long, so others go on after each *)
let matches w selector =
  let holds =
    match Raw.scripted selector with
    | Some holds -> holds
    | None -> let decode = lazy (Raw.decode ?only:(Matcher.paths selector)) in fun raw -> Matcher.matches selector (Lazy.force decode raw)
  in
  fun (raw : Raw.t) -> raw.sure || begin Catalog.keep_pace w; holds raw end

(* most often C is sure of all of them *)
let those_that matches batch = if List.for_all (fun (raw : Raw.t) -> raw.sure) batch then batch else List.filter matches batch

(* To begin a calculation takes as long as to look at so many documents one after the other, if they are not large. So with no more than these none is begun. *)
let few = ref 8
let are_few raws = List.compare_length_with raws !few <= 0 && List.fold_left (fun n (raw : Raw.t) -> n + raw.size) 0 raws <= 1 lsl 13

(* a calculation that nobody has given anything yet, and what closes it *)
let begun (w : _ Catalog.work) ?collation ?series ~matches asked =
  let t = Calculate.begin_ ?collation ?series ~pace:(fun () -> Catalog.keep_pace w) ~matches asked in
  (t, Store.hold w.txn (fun () -> Calculate.close t))

(* The same for one batch after the other, and it is there once C is not sure of a document. What a selector computes C does not know for one alone, but for
   many at once: that is a calculation, which is to be closed behind the last batch. *)
type sieve = { matches : Raw.t -> bool; at_once : (Calculate.t * (unit -> unit)) option Lazy.t }

let sieve w selector =
  lazy
    (let matches = matches w selector and collation = Matcher.collation selector in
     let calculation () =
       match Calculation.of_test ?collation (Raw.test selector) with { own = 0; _ } -> None | asked -> Some (begun w ?collation ~matches asked)
     in
     { matches; at_once = (if Selector.computes (Matcher.test selector) then Lazy.from_fun calculation else Lazy.from_val None) })

let sift sieve batch =
  if List.for_all (fun (raw : Raw.t) -> raw.sure) batch then batch
  else
    let { matches; at_once } = Lazy.force sieve in
    match if are_few (List.filter (fun (raw : Raw.t) -> not raw.sure) batch) then None else Lazy.force at_once with
    | Some (t, _) -> Calculate.sift t batch
    | None -> List.filter matches batch

let close_sieve sieve =
  if Lazy.is_val sieve then
    let { at_once; _ } = Lazy.force sieve in
    if Lazy.is_val at_once then Option.iter (fun (_, close) -> close ()) (Lazy.force at_once)

(* the same for one that C has not been asked about *)
let meets w selector =
  let test = Raw.test selector and matches = matches w selector in
  fun raw -> match Raw.ask test raw with Some meets -> meets | None -> matches { raw with sure = false }

(* ---- the documents bit by bit ---------------------------------------------------------------------- *)

(* [next] gives those that match, no more than so many, and can give none before the end, as after so many [steps]. [pass] is there if nobody has to look at them, and
   [far], which says how far one of them is, if they come from near to far. [spent] counts the documents with what else has taken as long as one, and it [foretells]
   how many of the next ones match unless it goes from one part to another. *)
type source = {
  next : ?steps:int -> int -> Raw.t list;
  pass : (int -> int) option;
  far : (Raw.t -> float) option;
  at_end : unit -> bool;
  documents : unit -> int;
  spent : unit -> int;
  foretells : bool;
  close : unit -> unit;
}

let foretells (plan : _ Plan.t) = plan.merged || List.compare_length_with plan.scans 1 <= 0

let scanning (w : _ Catalog.work) records selector ~wanted ?begun (way : Way.t) =
  let sieve = sieve w selector and test = Way.test way selector in
  let scan, close = match begun with Some scan -> scan | None -> Way.scan w records way ~at_once:(min at_once wanted) in
  { next = (fun ?steps most -> let batch = Scan.next ?steps scan test ~most in if way.plan.exact then batch else sift sieve batch);
    pass = (if way.plan.exact then Some (fun most -> Scan.skip scan ~most) else None);
    far = None;
    at_end = (fun () -> Scan.at_end scan);
    documents = (fun () -> Scan.documents scan);
    spent = (fun () -> Scan.spent scan);
    foretells = foretells way.plan;
    close = (fun () -> close_sieve sieve; close ()) }

(* If nobody knows how many are wanted, it begins with a few. *)
let nearing (w : _ Catalog.work) records (near : Matcher.near) ~wanted ?behind way (n : _ Plan.nearest) =
  let path = Path.parse near.field and matches = matches w near.others and from = Matcher.distance near in
  let distance = let decode = Raw.decode ~only:[ near.field ] in fun raw -> from (decode raw) in
  let measure raw = if matches raw then let d = distance raw in if Geo.is_in_range near.centre d then Some d else None else None in
  let search, close = Way.nearest w records ~at_once:(min at_once wanted) ?behind way n near.centre in
  let most = ref (if wanted <= at_once then wanted else 32) in
  let next ?steps:_ wanted =
    let found = Near.next search ~path ~certain:n.certain ~others:(Raw.test near.others) ~most:(min wanted !most) ~measure in
    most := min at_once (2 * !most);
    found
  in
  let documents () = Near.documents search in
  { next; pass = None; far = Some (Near.far search ~path ~distance); at_end = (fun () -> Near.at_end search); documents; spent = documents; foretells = true; close }

(* [begun] is a scan of this way that goes on. *)
let source w records selector ~wanted ?behind ?begun (way : Way.t) =
  let source =
    match (way.plan.nearest, Matcher.near selector) with
    | Some nearest, Some near -> nearing w records near ~wanted ?behind way nearest
    | _ -> scanning w records selector ~wanted ?begun way
  in
  let counted n = Way.matched way n; n in
  if way.look = None then source
  else
    { source with
      next = (fun ?steps most -> let batch = source.next ?steps most in ignore (counted (List.length batch)); batch);
      pass = Option.map (fun pass most -> counted (pass most)) source.pass }

let rec drop skip = function _ :: rest when skip > 0 -> drop (skip - 1) rest | batch -> (batch, skip)

(* So many of a source but for the first [skip], which are passed over in large steps: no more than [at_once] of them first, and then twice as many
   each time, as far as that goes. *)
let rec some_of (w : _ Catalog.work) s ~skip ~limit ~at_once:some () =
  Catalog.keep_pace w;
  if limit = 0 || s.at_end () then (s.close (); Seq.Nil)
  else
    match s.pass with
    | Some pass when skip > 0 -> some_of w s ~skip:(skip - pass skip) ~limit ~at_once:some ()
    | _ -> (
      let wanted = Int.min limit some in
      match drop skip (s.next (if skip > at_once - wanted then at_once else skip + wanted)) with
      | [], skip -> some_of w s ~skip ~limit ~at_once:some ()
      | batch, _ -> Seq.Cons (batch, some_of w s ~skip:0 ~limit:(limit - List.length batch) ~at_once:(Int.min at_once (2 * some))))

(* The documents that match, [limit] of them but for the first [skip]. *)
let matching (w : _ Catalog.work) records selector ?(skip = 0) ?(limit = max_int) ?(at_once = at_once) (way : Way.t) : Raw.t list Seq.t =
  match Way.one_id way with
  | Some id -> (
    let found = Store.find w.txn records id in
    Way.by_key way ~found:(found <> None);
    match found with
    | Some raw when way.plan.exact || meets w selector raw ->
      Way.matched way 1;
      if skip = 0 then Seq.return [ raw ] else Seq.empty
    | _ -> Seq.empty)
  | None -> fun () -> some_of w (source w records selector ~wanted:(Num.sum skip limit) way) ~skip ~limit ~at_once ()

(* Another way costs as much as [most] documents. This one is left if those that are missing would take as long if they came as often as so far, or, for as long as few were
   found and that says little, somewhat more often. It is looked at after each eighth of that, but for the first few. *)
let is_lost ~foretells ~most ~spent ~found ~wanted =
  let missing = float_of_int spent *. float_of_int (wanted - found) /. float_of_int (found + 1) in
  let chance = if spent < most then 1. +. (2. /. sqrt (float_of_int (found + 1))) else 1. in
  (spent >= most || (foretells && spent > 32 + (most / 8))) && (spent > Num.sum most most || missing >= chance *. float_of_int most)

(* The first of them, if they come soon enough. The source stays open. *)
let soon (w : _ Catalog.work) s ~skip ~limit ~most =
  let all = Num.sum skip limit in
  let rec go left found =
    Catalog.keep_pace w;
    if left = 0 || s.at_end () then Some (fst (drop skip (List.concat (List.rev found))))
    else if is_lost ~foretells:s.foretells ~most ~spent:(s.spent ()) ~found:(all - left) ~wanted:all then None
    else let batch = s.next ~steps:((most / 8) + 1) left in go (left - List.length batch) (batch :: found)
  in
  go all []

(* the same, for who wants no more of it *)
let only_soon w source ~skip ~limit ~most =
  let found = soon w source ~skip ~limit ~most in
  source.close ();
  found

(* The same in another order, unless there is no end after [most] documents, or that is to be expected. A scan that has what they are sorted by in its entries leaves the
   documents to the sort, which fetches those that it gives. From when on [only_keys] are asked for, it fetches none, and those may be among them that do not
   match, if all are wanted. *)
let sorting (w : _ Catalog.work) records selector order ~wanted ?(most = max_int) ?(only_keys = ref false) (way : Way.t) =
  let sieve = sieve w selector and test = Way.test way selector in
  let key = let decode = Raw.decode ~only:(List.map fst (Sorter.fields order)) in fun raw -> Sort_key.of_document order (decode raw) in
  let scan, close_scan = Way.scan w records way in
  let sort = Sort.create ~wanted in
  let close_sort = Store.hold w.txn (fun () -> Way.fetched way (Sort.fetched sort); Sort.close sort) in
  let close () = close_sieve sieve; close_sort () in
  let spent () = Scan.spent scan + Sort.fetched sort in
  let foretells = foretells way.plan in
  let is_lost () = let spent = spent () and found = Int.min wanted (Sort.sure sort) in spent > most || is_lost ~foretells ~most ~spent ~found ~wanted in
  let take () =
    Catalog.keep_pace w;
    List.iter (fun raw -> Sort.add sort raw ~key:(key raw)) (sift sieve (Sort.take sort scan test order ~most:((most / 8) + 1)))
  in
  let is_open () = (not (Scan.at_end scan)) || Sort.is_full sort scan in
  while is_open () && not (is_lost ()) do take () done;
  let is_done = not (is_open ()) and before = Scan.documents scan and spent_before = Scan.spent scan in
  close_scan ();
  if not is_done then begin close (); None end
  else begin
    Way.matched way (Sort.taken sort);
    let documents () = before + Sort.fetched sort and spent () = spent_before + Sort.fetched sort in
    let are_enough () = !only_keys && (way.plan.exact || wanted = max_int) in
    let next ?steps most = if are_enough () then Sort.next sort None ~most ~only_keys:true else sift sieve (Sort.next sort test ~most ?steps) in
    let pass = if way.plan.exact then Some (fun most -> Sort.skip sort ~most) else None in
    Some { next; pass; far = None; at_end = (fun () -> Sort.at_end sort); documents; spent; foretells; close }
  end

(* ---- queries ------------------------------------------------------------------------------------------ *)

let limited_to most batches =
  match most with
  | None -> batches
  | Some most ->
    let n = ref 0 in
    Seq.map (fun batch -> n := !n + List.length batch; if !n > most then Refused.refuse 292 "more than %d documents for one query" most; batch) batches

let limit_of (q : Observer.query) = if q.limit = 0 then max_int else q.limit

let first_ones w (c : Catalog.collection) ?test (q : Observer.query) ~most =
  let by_id = Place.by_id w c && (not c.long_ids) && Collation.same c.collation q.collation in
  Calculation.of_ (First { order = q.order; by_id; skip = q.skip; most }) ?collation:q.collation ?test ()

(* In an order that no index has the columns of one can tell which documents are the first ones, and only these are looked up. So they can where the first ones
   in an index were not enough. *)
let rec by_columns (w : _ Catalog.work) (c : Catalog.collection) records (q : Observer.query) ~wanted (usual : Way.plan) =
  let weight = Way.weight ~wanted w c records usual in
  let choose usual = Column_way.choose w c records q.selector ~usual ~calculation:(fun ?test () -> first_ones w c ?test q ~most:(limit_of q)) in
  let has_hint = match w.hint with Some { on; _ } -> String.equal on c.name | None -> false in
  match usual.instead with
  | None when usual.sorted && not has_hint -> (usual, weight)
  | Some (most, other) when not has_hint ->
    let other =
      match choose { weight with takes = lazy (most * Way.costs.fetched) } with
      | Some columns -> (columns.takes / Way.costs.fetched, Lazy.from_val columns.plan)
      | None -> (most, lazy (fst (by_columns w c records q ~wanted (Lazy.force other))))
    in
    ({ usual with instead = Some other }, weight)
  | _ -> (
    match choose weight with
    | Some columns -> (columns.plan, { weight with takes = Lazy.from_val columns.takes })
    | None -> (usual, weight))

let has_columns (c : Catalog.collection) (q : Observer.query) = Sorter.fields q.order <> [] && Column_way.are_there c

let planned ?(now = max_int) w c records (q : Observer.query) =
  let wanted = Int.min now (Observer.wanted q) in
  let usual = Way.plan w c records q.selector q.order ~reading:true ~wanted in
  if has_columns c q then fst (by_columns w c records q ~wanted usual) else usual

(* the plan for a query, and what that takes *)
type weighed = { asked : Observer.query; usual : Way.plan; weight : Way.weight }

let weighed w c records (asked : Observer.query) =
  let wanted = Observer.wanted asked in
  let usual = Way.plan w c records asked.selector asked.order ~reading:true ~wanted in
  let usual, weight = if has_columns c asked then by_columns w c records asked ~wanted usual else (usual, Way.weight ~wanted w c records usual) in
  { asked; usual; weight }

let way ?now w c records (q : Observer.query) = Way.followed w c q.selector (planned ?now w c records q)

(* The first ones, as the columns of an index have told them, which are read once somebody asks for these. *)
let told_by_columns ?(only_keys = ref false) (w : _ Catalog.work) c records (q : Observer.query) (way : Way.t) ~limit ~at_once () =
  let asked = Option.get (first_ones w c ?test:(if Matcher.is_all q.selector then None else Some (Raw.test q.selector)) q ~most:limit) in
  let t, close = begun w ?collation:q.collation ~matches:(matches w q.selector) asked in
  Column_way.read w records way asked t;
  let rec go batches () =
    Catalog.keep_pace w;
    match batches () with
    | Seq.Nil -> if not !only_keys then close (); Seq.Nil
    | Cons (batch, rest) -> if not !only_keys then Way.fetched way (List.length batch); Seq.Cons (batch, go rest)
  in
  go (Calculate.documents ~only_keys ~at_once t) ()

(* from near to far, where no index gives them so *)
let by_distance ?most w records (q : Observer.query) near way =
  let distance = Matcher.distance near and decode = Raw.decode ?only:(Matcher.paths q.selector) in
  let nearest = Best.make (Observer.wanted q) (fun (a, _) (b, _) -> Float.compare a b) in
  let add raw = Best.add nearest (distance (decode raw), raw) in
  Seq.iter (List.iter add) (limited_to (if q.limit = 0 then most else None) (matching w records q.selector way));
  Seq.return (List.of_seq (Seq.drop q.skip (Seq.map snd (List.to_seq (Best.list nearest)))))

(* in an order that asks how far they are *)
let by_what_is_told ?most w records (q : Observer.query) (near : Matcher.near) way =
  let decode = Raw.decode ~only:(near.field :: List.filter (( != ) Scored.field) (List.map fst (Sorter.fields q.order))) in
  let found = Seq.concat_map List.to_seq (limited_to (if q.limit = 0 then most else None) (matching w records q.selector way)) in
  let first = Sorter.sort_by ~limit:(Observer.wanted q) q.order (fun raw -> Observer.told q (decode raw)) found in
  Seq.return (List.of_seq (Seq.drop q.skip (List.to_seq first)))

let is_text (q : Observer.query) = Matcher.has_text q.selector

let without_texts name = Refused.refuse 27 "text index required for $text query (no such collection '%s')" name

(* The documents, if there are any. For a [$text] there has to be an index, and what this transaction has written of texts in it. *)
let table (w : _ Catalog.work) (c : Catalog.collection) q =
  let table = Catalog.table w c in
  if is_text q && table = None then without_texts c.name;
  if is_text q || Option.is_some w.hint then Catalog.write_texts w;
  table

let texts w c records q way = Text_reader.find w records way q ~others:(fun selector plan -> matching w records selector (Way.again w c plan))
let one_by_one found = Seq.map (fun it -> [ it ]) found

let rec follow ?most ?only_keys ?(at_once = at_once) w c records (q : Observer.query) (way : Way.t) =
  let limit = limit_of q and any_order = Sorter.fields q.order = [] in
  limited_to most
    (match Matcher.near q.selector with
     | _ when Option.is_some way.plan.text -> one_by_one (Seq.map (fun (found : Text_reader.found) -> found.raw) (texts w c records q way))
     | Some near when any_order && Option.is_none way.plan.nearest -> by_distance ?most w records q near way
     | Some near when List.mem_assoc Scored.field (Sorter.fields q.order) -> by_what_is_told ?most w records q near way
     | _ -> (
       let in_order = any_order || way.plan.sorted and skip = q.skip in
       (* to sort them, one more than there may be is enough to refuse *)
       let limit = match most with Some most when most < limit && not in_order -> most + 1 | _ -> limit in
       let wanted = Num.sum skip limit in
       let sorting ?most () = sorting w records q.selector q.order ~wanted ?most ?only_keys way in
       match way.plan.instead with
       | None when Option.is_some (Column_way.index way.plan) -> told_by_columns ?only_keys w c records q way ~limit ~at_once
       | None when in_order -> matching w records q.selector way ~skip ~limit ~at_once
       | None -> fun () -> some_of w (Option.get (sorting ())) ~skip ~limit ~at_once ()
       | Some (enough, other) -> (
         let found =
           if in_order then Option.map Seq.return (only_soon w (source w records q.selector ~wanted way) ~skip ~limit ~most:enough)
           else Option.map (fun source -> some_of w source ~skip ~limit ~at_once) (sorting ~most:enough ())
         in
         match found with Some found -> found | None -> follow ?most ?only_keys ~at_once w c records q (Way.instead w way (Lazy.force other)))))

let found ?most w c q = match table w c q with None -> Seq.empty | Some records -> follow ?most w c records q (way w c records q)
let given batches give = List.concat (List.of_seq (Seq.map (List.map give) batches))

let find ?most w c (q : Observer.query) ~(give : ?score:float -> Raw.t -> 'a) =
  match table w c q with
  | Some records when q.scored ->
    given (limited_to most (one_by_one (texts w c records q (way w c records q)))) (fun (found : Text_reader.found) -> give ?score:found.score found.raw)
  | _ -> given (found ?most w c q) (fun raw -> give raw)

(* Where a document is and what it is sorted by has to be read, too, though nobody may ask for the fields themselves. *)
let with_beside ?only (q : Observer.query) =
  let by = if List.mem "sortKey" q.beside then Sorter.fields q.order else [] and has_record = List.mem "recordId" q.beside in
  let near = Option.map (fun (near : Matcher.near) -> near.field) (Matcher.near q.selector) in
  let also = Option.to_list near @ List.filter (( != ) Scored.field) (List.map fst by) in
  let decode = Raw.decode ?only:(Option.map (List.append also) only) in
  let shown v = if v == Path.empty then Bson.Null else v in
  let key doc = if by = [] then [] else [ ("sortKey", Bson.Array (List.map shown (Sorter.key q.order doc))) ] in
  let record (raw : Raw.t) = if has_record then [ ("recordId", Place.shown (Raw.key raw)) ] else [] in
  fun ?score raw ->
    let doc = Observer.told q (Scored.put score (decode raw)) in
    if List.is_empty q.beside then doc else Scored.set (record raw @ key doc) doc

let is_whole (q : Observer.query) = q.projection == Projection.none

let project ?(keep = false) ?only (q : Observer.query) =
  match if is_whole q then None else Shown.of_query q with
  | None when is_whole q && not (Observer.looks_beside q) -> let decode = Raw.decode ?only in fun ?score:_ raw -> decode raw
  | Some shown -> fun ?score:_ raw -> Shown.decode shown raw
  | None ->
    let only = if is_whole q then only else if Projection.positional q.projection then None else Projection.paths q.projection in
    let show = Observer.project q in
    if Observer.looks_beside q then
      let read = with_beside ?only q in
      fun ?score raw -> let doc = read ?score raw in if keep then Scored.carry doc (show doc) else show doc
    else let decode = Raw.decode ?only in fun ?score:_ raw -> show (decode raw)

let encode (q : Observer.query) =
  if is_whole q then fun ?score:_ raw -> Raw.document raw
  else
    match Shown.of_query q with
    | Some shown -> fun ?score:_ raw -> Shown.encode shown raw
    | None -> let project = project q in fun ?score raw -> Limits.encode_made (project ?score raw)

(* ---- in parts --------------------------------------------------------------------------------------------- *)

(* Behind this key of the collection, or of the index that the plan reads, or from the beginning if it is empty, with what is still to be
   skipped and how many more are wanted. The plan is good for an index with these arrays. *)
type place = { plan : Way.plan; arrays : int list; key : string; skip : int; left : int }

(* By this index from near to far, behind the document that is so far away and has this key. *)
type farther = { index : string; behind : float * string; left : int }
type rest = After of place | Farther of farther | Keys of string list | Texts of Text_reader.rest | Measured of rest Unpacked.rest

let held = function
  | After _ | Farther _ -> 0
  | Keys keys -> List.fold_left (fun n key -> n + 40 + String.length key) 0 keys
  | Texts rest -> Text_reader.held rest
  | Measured rest -> Unpacked.held rest

(* Whether the documents come as they lie in the collection, or in an index of which the plan reads one entry of each. Then the last one
   tells where to go on, and their number does not matter. *)
let as_they_lie (q : Observer.query) (plan : Way.plan) =
  match plan with
  | { scans = [ { runs = [ _ ]; once = false; _ } ]; sorted; instead = None; _ } -> (sorted || Sorter.fields q.order = []) && Matcher.near q.selector = None
  | _ -> false

let index_of (plan : Way.plan) = match plan.scans with [ { source = Entries index; _ } ] -> Some index | _ -> None

let is_in (range : Plan.range) key = String.compare range.lo key <= 0 && Option.fold ~none:true ~some:(fun hi -> String.compare key hi < 0) range.hi

(* Where such a plan comes upon the document. With arrays it can have other entries too, where the plan does not look or passes them by. *)
let place_in (plan : Way.plan) =
  match plan.scans with
  | [ ({ source = Entries index; runs; values; _ } as scan) ] ->
    let decode = Entries.decode index and ranges = List.concat_map Plan.all_ranges runs and whole = Way.whole plan in
    fun raw ->
      let id = Raw.key raw in
      let leads_to_it entry = List.exists (fun range -> is_in range entry) ranges && Scan.admits values ~whole entry ~id in
      let entries = List.map (fun key -> key ^ id) (Entries.of_record index (decode raw)).keys in
      List.find_opt leads_to_it (List.sort (Way.in_order scan) entries)
  | _ -> fun raw -> Some (Raw.key raw)

(* With as many arrays as there were. Another one can have its number and its name by now. *)
let is_there w (c : Catalog.collection) (index : Catalog.index) ~arrays =
  let what spec = Bson.doc (Key.description spec) and declared = Key.declared index.spec in
  let same (other : Catalog.index) = other.number = index.number && (other.spec == declared || Bson.equal (what other.spec) (what declared)) in
  let has_these (other : Catalog.index) = List.equal Int.equal other.arrays arrays in
  let is_so (other : Catalog.index) =
    match Key.part index.spec with
    | None -> has_these other
    | Some part -> (
      match Catalog.on_path w other part.view with
      | Some ({ spec = { wildcard = Some { part = Some now; _ }; _ }; _ } as other) -> now.at = part.at && has_these other
      | _ -> false)
  in
  List.exists (fun (other : Catalog.index) -> same other && Catalog.usable w other && is_so other) c.indexes

(* If a scan turns in each group, the rest of that of the key comes first. *)
let behind key plan =
  let there (s : _ Plan.scan) : Plan.range list =
    let { Plan.lo; hi } = Plan.point (Way.group s key) and next = key ^ "\000" in
    match (s.backwards, s.turns, hi) with
    | true, 0, _ -> [ { lo = ""; hi = Some key } ]
    | false, 0, _ -> [ { lo = next; hi = None } ]
    | true, _, _ -> [ { lo = next; hi }; { lo = ""; hi = Some lo } ]
    | false, _, Some behind -> [ { lo; hi = Some key }; { lo = behind; hi = None } ]
    | false, _, None -> [ { lo; hi = Some key } ]
  in
  if key = "" then plan else Plan.within there plan

(* what was taken: how many, the last of them, and what there may be behind it *)
type 'it taken = { count : int; last : 'it option; more : 'it list Seq.t option }

let rec split n = function it :: rest when n = 1 -> (Some it, rest) | _ :: rest -> split (n - 1) rest | [] -> (None, [])

(* Whether there is more behind the last one is not looked for: that could take long. [put] says how many of some it takes, no more than [most], and none if
   there is no room for another one. *)
let take ~docs ~put batches =
  let rec go count last batch batches =
    let ended more = { count; last; more } in
    match batch with
    | _ when count = docs -> ended (Some (Seq.cons batch batches))
    | [] -> ( match batches () with Seq.Nil -> ended None | Cons (batch, batches) -> go count last batch batches)
    | _ -> (
      match put batch ~most:(docs - count) with
      | 0 -> ended (Some (Seq.cons batch batches))
      | n -> let last, rest = split n batch in go (count + n) last rest batches)
  in
  go 0 None [] batches

(* the last first *)
type 'a listed = { mutable used : int; mutable all : 'a list }

let nothing_listed () = { used = 0; all = [] }
let all_listed listed = List.rev listed.all

let list listed ~bytes ~give ~size batch ~most =
  let rec go n = function
    | it :: rest when n < most ->
      let x = give it in
      let used = listed.used + size x in
      if listed.all <> [] && used > bytes then n
      else begin
        listed.used <- used;
        listed.all <- x :: listed.all;
        go (n + 1) rest
      end
    | _ -> n
  in
  go 0 batch

let rec after key = function k :: rest -> if String.equal k key then rest else after key rest | [] -> []

(* In a capped collection the oldest go, and with them perhaps some that were not read yet: that can only be known by the last one. *)
let check_place (w : _ Catalog.work) c records ~tail key =
  if key <> "" && (not (Place.by_id w c)) && Store.find w.txn records key = None then
    Refused.refuse 136 "CollectionScan died due to %s. Last seen record id: RecordId(%d)"
      (if tail then "failure to restore tailable cursor position" else "position in capped collection being deleted")
      (Store.number key)

(* From there on, and where that ends. One with a [tail] has no end: it goes on with what is written later. *)
let lying (w : _ Catalog.work) c records (q : Observer.query) ~tail ~writing ~docs ~take ~look place =
  if index_of place.plan = None && not writing then check_place w c records ~tail place.key;
  let at_once = if place.skip > 0 then at_once else Int.min docs at_once in
  let way = { Way.plan = behind place.key place.plan; look } in
  let { count; last; more } = take (matching w records q.selector way ~skip:place.skip ~limit:(Int.min docs place.left) ~at_once) in
  let left = if Way.one_id way <> None then 0 else if place.left = max_int then max_int else place.left - count in
  let from key = Some (After { place with key; skip = 0; left }) in
  match if more = None && tail then Store.first ~rev:true w.txn records else None with
  | None -> if more = None || left = 0 then None else from (Option.get (place_in place.plan (Option.get last)))
  | Some _ when count = 0 && place.skip > 0 -> Some (After place)
  | Some newest -> from (Raw.key newest)

(* What is near, and where that ends: so many documents, if they are found among so many. *)
let approaching (w : _ Catalog.work) records (q : Observer.query) ?behind (way : Way.t) ~skip ~left ~docs ~most ~take =
  let now = Int.min docs left in
  let source = source w records q.selector ~wanted:(Num.sum skip now) ?behind way in
  let part found =
    let { count; last; more } = take (Seq.return found) in
    let left = if left = max_int then left else left - count in
    match (source.far, way.plan.nearest, last) with
    | Some far, Some { index; _ }, Some last when more <> None && left > 0 ->
      Some (Farther { index = index.spec.name; behind = (far last, Raw.key last); left })
    | _ -> None
  in
  let part = Option.map part (soon w source ~skip ~limit:now ~most) in
  source.close ();
  part

(* The keys of those that come behind this place, if its index is gone meanwhile, or has got arrays. *)
let remaining w c records (q : Observer.query) { plan; key; left; _ } =
  let in_order = Way.in_order (List.hd plan.scans) and place_in = place_in plan in
  let placed raw = match place_in raw with Some place when in_order place key > 0 -> Some (place, Raw.key raw) | _ -> None in
  let all = matching w records q.selector (Way.choose w c records q.selector Sorter.none ~reading:true ~wanted:max_int) in
  let found = List.sort (fun (a, _) (b, _) -> in_order a b) (List.concat_map (List.filter_map placed) (List.of_seq all)) in
  List.map snd (List.filteri (fun i _ -> i < left) found)

let next_into ?most ?(tail = false) ?(writing = false) (w : _ Catalog.work) c (q : Observer.query) ~from ~docs
    ~(put : ?score:float -> Raw.t list -> most:int -> int) =
  (* what a [$text] has found knows itself how to go on *)
  let texts_of found =
    let put found ~most = match found with (it : Text_reader.found) :: _ -> put ?score:it.score [ it.raw ] ~most | [] -> 0 in
    let { last; more; _ } = take ~docs ~put (one_by_one found) in
    if more = None then None else Option.map (fun rest -> Texts rest) (Text_reader.rest (Option.get last))
  in
  let take batches = take ~docs ~put:(fun batch ~most -> put batch ~most) batches in
  let keys = function [] -> None | keys -> Some (Keys keys) in
  (* without those that are gone, or do not match any more *)
  let these records all =
    let meets = meets w (Chance.once_more q.selector) in
    let still key = match Store.find w.txn records key with Some raw when meets raw -> [ raw ] | _ -> [] in
    let { count; last; more } = take (Seq.map still (List.to_seq all)) in
    Option.iter (fun effort -> Effort.fetched effort count) w.effort;
    keys (if more = None then [] else after (Raw.key (Option.get last)) all)
  in
  match (table w c q, from) with
  | None, _ -> None
  | Some records, Some (Texts rest) -> texts_of (Text_reader.go_on w c records rest)
  | Some records, None -> (
    let left = limit_of q in
    let way = way w c records q ~now:(if Matcher.near q.selector = None then max_int else Num.sum q.skip docs) in
    (* of the others only the keys are kept, and so no more are looked up at first than are asked for *)
    let all way =
      let only_keys = ref false in
      let { more; _ } = take (follow ?most ~only_keys ~at_once:(Int.min docs at_once) w c records q way) in
      only_keys := true;
      keys (match more with None -> [] | Some more -> List.concat_map (List.map Raw.key) (List.of_seq more))
    in
    match way.plan with
    | { text = Some _; _ } -> texts_of (texts w c records q way)
    | { nearest = Some _; instead; _ } when not writing -> (
      match approaching w records q way ~skip:q.skip ~left ~docs ~most:(Option.fold ~none:max_int ~some:fst instead) ~take with
      | Some part -> part
      | None -> all (Way.instead w way (Lazy.force (snd (Option.get instead)))))
    | plan when tail || (as_they_lie q plan && not (writing && index_of plan <> None)) ->
      let arrays = Option.fold ~none:[] ~some:(fun (index : Catalog.index) -> index.arrays) (index_of plan) in
      lying w c records q ~tail ~writing ~docs ~take ~look:way.look { plan; arrays; key = ""; skip = q.skip; left }
    | _ -> all way)
  | Some _, Some (Measured _) -> from
  | Some records, Some (Farther { index; behind; left }) ->
    Option.get (approaching w records q ~behind (Way.toward w c records ~index q.selector) ~skip:0 ~left ~docs ~most:max_int ~take)
  | Some records, Some (After place) when Option.fold ~none:true ~some:(is_there w c ~arrays:place.arrays) (index_of place.plan) ->
    lying w c records q ~tail ~writing ~docs ~take ~look:(Way.again w c place.plan).look place
  | Some records, Some (After place) -> these records (remaining w c records q place)
  | Some records, Some (Keys all) -> these records all

let next ?most ?writing w c q ~from ~docs ~bytes ~give ~size =
  let found = nothing_listed () in
  let rest = next_into ?most ?writing w c q ~from ~docs ~put:(fun ?score -> list found ~bytes ~give:(fun raw -> give ?score raw) ~size) in
  (all_listed found, rest)

(* ---- time series, by asking their buckets ------------------------------------------------------------------- *)

(* None has an index of texts, and in a pipeline the measurements come out of a stage of their own. *)
let ask_buckets (c : Catalog.collection) series q = if is_text q then without_texts c.name; Unpacked.ask series q
let only_first w c q = if is_text q && Option.is_some (Catalog.series w c) then Text_index.not_first ()

(* The order and the limits are left to others. Each batch is gone when the next one comes. *)
let measured ?only w c series (q : Observer.query) =
  let asked = ask_buckets c series q in
  Unpacked.batches w asked ?only (found w c (Unpacked.of_buckets asked))

let in_parts (q : Observer.query) = Sorter.fields q.order <> [] || q.skip > 0 || q.limit > 0

(* a measurement lies nowhere by itself *)
let nowhere (q : Observer.query) = if List.is_empty q.beside then q else { q with beside = [] }

let next_measured ?most ?only w c series (q : Observer.query) ~from ~docs ~bytes =
  let asked = ask_buckets c series q in
  let read place ~most give = next w c (Unpacked.of_buckets asked) ~from:place ~docs:most ~bytes:max_int ~give:(fun ?score:_ raw -> give raw) ~size:(fun _ -> 0) in
  let from = match from with Some (Measured rest) -> rest | _ -> Unpacked.beginning q in
  let encode = encode (nowhere q) in
  let document raw = encode raw in
  let only = match only with None -> Projection.paths q.projection | only -> only in
  let found, rest = Unpacked.next w asked ?most ?only ~source:{ read } ~document ~from ~docs ~bytes () in
  (found, Option.map (fun rest -> Measured rest) rest)

let next_raw w (c : Catalog.collection) series q ~from ~docs ~bytes =
  let size = List.fold_left (fun n doc -> n + Codec.length doc) 0 in
  let found, rest = next w c q ~from ~docs ~bytes ~give:(fun ?score:_ bucket -> Unpacked.raw w series ?collation:c.collation bucket) ~size in
  (List.concat found, rest)

let copied ?most w c q =
  let copies = Gathered.create () in
  match take ~docs:max_int ~put:(Gathered.put copies ~bytes:max_int) (found ?most w c q) with
  | (_ : _ taken) -> Gathered.decoded copies
  | exception e -> Gathered.drop copies; raise e

let all ?most w c (q : Observer.query) =
  match Catalog.series w c with
  | None -> find ?most w c q ~give:(project q)
  | Some series when in_parts q -> List.map Codec.decode (fst (next_measured ?most w c series q ~from:None ~docs:max_int ~bytes:max_int))
  | Some series -> given (limited_to most (measured ?only:(Projection.paths q.projection) w c series q)) (project (nowhere q))

(* ---- counting and grouping ---------------------------------------------------------------------------------- *)

let counted (w : _ Catalog.work) records selector (way : Way.t) ~most =
  let scan, close = Way.scan w records way and test = Way.test way selector and sieve = sieve w selector in
  (* what is computed can be a mistake, and with enough of them nobody comes to it *)
  let one_after_the_other = most < max_int && Selector.computes (Matcher.test selector) in
  let rec go n =
    Catalog.keep_pace w;
    if n >= most || Scan.at_end scan then (close_sieve sieve; close (); min n most)
    else if way.plan.exact then go (n + Scan.skip scan ~most:(most - n))
    else if one_after_the_other then go (n + List.length (sift sieve (Scan.next scan test ~most:(most - n))))
    else
      let sure, others = Scan.count scan test in
      go (n + sure + List.length (sift sieve others))
  in
  go 0

(* [come] brings the documents to a calculation, and when all are there [give] gets it, with what closes it. *)
let calculating (w : _ Catalog.work) ?collation ?series selector asked ~come ~give =
  let t, close = begun w ?collation ?series ~matches:(matches w selector) asked in
  come t;
  let found = give t ~close in
  close ();
  found

(* One that knows the number without a look at any document needs nothing else. *)
let columns_to_count w c records selector (usual : Way.plan) ~most =
  if most < max_int || usual.exact then None
  else
    let usual = Way.weight w c records usual in
    Column_way.choose w c records selector ~usual ~calculation:(Calculation.of_ How_many ?collation:(Matcher.collation selector))

(* The entries of one key lie side by side, and each has the key first and then where its document lies. *)
let alike (w : _ Catalog.work) c (index : Catalog.index) ~bytes =
  let left = ref bytes and groups = ref [] and decode = Raw.decode ~only:[ "_id" ] in
  let id place =
    let found = Option.bind (Catalog.table w c) (fun records -> Store.find w.txn records place) in
    let it = Option.fold ~none:(Bson.Document []) ~some:decode found in
    left := !left - Codec.length it;
    Option.value ~default:Bson.Null (Bson.get it "_id")
  in
  let close ids = if ids <> [] then groups := List.rev ids :: !groups in
  let rec go key first ids entries =
    match entries () with
    | Seq.Nil -> close ids; true
    | Cons _ when !left <= 0 -> close ids; false
    | Cons (((key_and_id, _) as entry), rest) ->
      Catalog.keep_pace w;
      let place = Place.of_entry entry in
      let its = String.sub key_and_id 0 (String.length key_and_id - String.length place) in
      if not (String.equal its key) then (close ids; go its place [] rest)
      else go key first (id place :: (if ids = [] then [ id first ] else ids)) rest
  in
  let its : Store.range = if index.spec.kind = Text then { lo = Key.key_of_term; hi = Some (Key.key_of_term ^ "\255") } else Store.everything in
  let all = go "" "" [] (Store.entries_of w.txn (Catalog.to_read w index) its) in
  (List.rev !groups, all)

let all_matching w c ?limit selector = found w c (Observer.matching ?limit selector)

(* What a pipeline begins with: all that a way leads to, of which nobody has asked yet whether it matches, or the same out of columns, for the calculation
   that was named, or documents in batches, and for how many each of one stands. *)
type beginning =
  | Along of Store.db * Way.t
  | Columns of Store.db * Column_way.t * Way.t
  | Batches of (int * Raw.t list) Seq.t
  | Buckets of Store.db * Way.t * Unpacked.t * string list option  (** of a time series, whose measurements have these fields for who asks for documents *)

let in_buckets ?only w c series q =
  let asked = ask_buckets c series q in
  let q = Unpacked.of_buckets asked in
  match table w c q with None -> Batches Seq.empty | Some records -> Buckets (records, way w c records q, asked, only)

let each batches = Batches (Seq.map (fun batch -> (1, batch)) batches)
let wants_all (q : Observer.query) = q.skip = 0 && q.limit = 0 && Matcher.near q.selector = None

let is_plain (q : Observer.query) (way : Way.t) =
  match way.plan with
  | { text = None; nearest = None; instead = None; each = 0; sorted; _ } -> wants_all q && (sorted || Sorter.fields q.order = []) && Way.one_id way = None
  | _ -> false

(* Columns have the documents as they lie, and who insists on that order wants them from there. *)
let columns_for ?wanted w c records (q : Observer.query) usual =
  let choose wanted = Column_way.choose w c records q.selector ~usual ~calculation:(Calculation.of_ wanted ?collation:q.collation) in
  if wants_all q && Sorter.fields q.order = [] && not (Sorter.natural q.order) then Option.bind wanted choose else None

(* The plan to all documents, and the columns that can be read in their place if that takes less. *)
let plans ?most ?wanted w c records q =
  let { usual; weight; _ } = weighed w c records q in
  (usual, if most = None then columns_for ?wanted w c records q weight else None)

(* A way was [given_up] before one of these was turned to. *)
let following ?most ?given_up w c records q (usual, columns) =
  let way plan = match given_up with Some before -> Way.instead w before plan | None -> Way.followed w c q.Observer.selector plan in
  match columns with
  | Some columns -> Columns (records, columns, way columns.plan)
  | None -> let way = way usual in if most = None && is_plain q way then Along (records, way) else each (follow ?most w c records q way)

(* All of these batches, if they are few and each stands for one; or the batches again, for nobody can ask for them twice. *)
let all_if_few batches =
  let rec go found batches =
    match batches () with
    | Seq.Nil -> Either.Left found
    | Cons ((1, batch), rest) when are_few (found @ batch) -> go (found @ batch) rest
    | more -> Right (if found = [] then fun () -> more else Seq.cons (1, found) (fun () -> more))
  in
  go [] batches

(* Where the documents lie. What is [wanted] of them is a calculation, and [give] gets it when all have come to it, with what closes it. If they are few, or if
   there is no such calculation, it is [alone] that gets them. *)
let calculated (w : _ Catalog.work) c (q : Observer.query) beginning ~wanted ~alone ~give =
  let matches = matches w q.selector in
  let calculating ?series = calculating w ?collation:q.collation ?series q.selector ~give in
  let calculate ?test come ~otherwise =
    match Calculation.of_ wanted ?collation:q.collation ?test () with None -> alone (otherwise ()) | Some asked -> calculating asked ~come
  in
  let from_batches ~passing batches =
    match if passing then Either.Right batches else all_if_few batches with
    | Left found -> alone (Seq.return found)
    | Right batches ->
      let otherwise () = Seq.concat_map (fun (times, batch) -> Seq.init times (fun _ -> batch)) batches in
      calculate (fun t -> Seq.iter (fun (times, batch) -> Calculate.give t ~times ~passing batch) batches) ~otherwise
  in
  match beginning with
  | Columns (records, columns, way) -> calculating columns.calculation ~come:(Column_way.read w records way columns.calculation)
  | Along (records, way) ->
    let test = Way.test way q.selector and scan, close = Way.scan w records way in
    let ends arrived = close (); Way.matched way arrived in
    Scan.fill scan test ~steps:(4 * !few) ~most:!few;
    let found = if Scan.at_end scan then Scan.items scan else [] in
    if Scan.at_end scan && are_few found then begin
      let found = those_that matches found in
      ends (List.length found);
      alone (Seq.return found)
    end
    else
      let otherwise () =
        let found = those_that matches (Scan.items scan) in
        Way.matched way (List.length found);
        Seq.cons found (some_of w (source w records q.selector ~wanted:max_int ~begun:(scan, close) way) ~skip:0 ~limit:max_int ~at_once)
      in
      calculate ?test (fun t -> Calculate.follow t scan ~begun:true; ends (Calculate.arrived t)) ~otherwise
  | Buckets (records, way, asked, only) -> (
    let buckets = Unpacked.of_buckets asked and test = if Matcher.is_all q.selector then None else Some (Raw.test q.selector) in
    let found () = follow w c records buckets way in
    match Calculation.of_ wanted ?collation:q.collation ?test () with
    | None | Some { result = Rows _; _ } -> from_batches ~passing:true (Seq.map (fun batch -> (1, batch)) (Unpacked.batches w asked ?only (found ())))
    | Some calculation ->
      let come t =
        if is_plain buckets way then begin
          let scan, close = Way.scan w records way in
          Calculate.follow t scan;
          close ();
          Way.matched way (Calculate.opened t)
        end
        else Seq.iter (Calculate.give t ~passing:true) (found ())
      in
      calculating ~series:(Unpacked.for_calculating asked ?only ()) calculation ~come)
  | Batches batches -> from_batches ~passing:false batches

let count (w : _ Catalog.work) c ?(most = max_int) selector =
  let all = Observer.matching selector in
  only_first w c all;
  match (table w c all, Catalog.series w c) with
  | None, _ -> 0
  | Some _, Some series when most = max_int && not (Matcher.is_all selector) ->
    let length batches = Seq.fold_left (fun n batch -> n + List.length batch) 0 batches and give t ~close:_ = Calculate.arrived t in
    calculated w c { all with collation = Matcher.collation selector } (in_buckets w c series all) ~wanted:How_many ~alone:length ~give
  | Some _, Some series ->
    let asked = ask_buckets c series all in
    Unpacked.count w asked ~most (found w c (Unpacked.of_buckets asked))
  | Some records, None when Matcher.is_all selector && w.hint = None -> min most (Store.entries w.txn records)
  | Some records, None -> (
    let usual = Way.plan w c records selector Sorter.none ~reading:(is_text all) ~wanted:most in
    let columns = columns_to_count w c records selector usual ~most in
    let way = Way.followed w c selector (Option.fold ~none:usual ~some:(fun (columns : Column_way.t) -> columns.plan) columns) in
    match (columns, usual.text) with
    | Some columns, _ ->
      let come = Column_way.read w records way columns.calculation and give t ~close:_ = Calculate.arrived t in
      calculating w ?collation:(Matcher.collation selector) selector columns.calculation ~come ~give
    | None, Some _ -> (
      match Text_reader.count w records way with
      | Some n -> min n most
      | None -> Seq.length (Seq.take most (texts w c records all way)))
    | None, None -> let n = counted w records selector way ~most in Way.matched way n; n)

(* the next ones are read when these are gone *)
let measured_in_parts ?only w c series q =
  let some = function
    | None -> None
    | Some from ->
      let found, rest = next_measured ?only w c series q ~from ~docs:1000 ~bytes:max_int in
      Some (Seq.map Codec.decode (List.to_seq found), Option.map Option.some rest)
  in
  Seq.concat (Seq.unfold some (Some None))

let has_place (c : Catalog.collection) name =
  List.exists (fun (i : Catalog.index) -> List.exists (fun (f : Key.field) -> f.is_place && f.name = name) i.shown.fields) c.indexes

(* How far a measurement is it says itself, and its bucket nothing of that. *)
let from_near ?only w c series (q : Observer.query) near =
  let distance = Matcher.distance near and nearest = Best.make (Observer.wanted q) (fun (a, _) (b, _) -> Float.compare a b) in
  Seq.iter (fun doc -> Best.add nearest (distance doc, doc)) (Chain.decoded (measured ?only:(Unpacked.both only (Matcher.paths q.selector)) w c series q));
  Seq.drop q.skip (Seq.map snd (List.to_seq (Best.list nearest)))

(* ---- one document of each group ------------------------------------------------------------------------------ *)

(* To jump from one group to the next pays if they are few for so many documents. How many there will be is told by how far the first ones have
   led, and told again when there are twice as many. *)
let jumping (w : _ Catalog.work) records selector (way : Way.t) ~most =
  let source = source w records selector ~wanted:max_int way and place = place_in way.plan in
  let left key = Way.expected w records (behind key way.plan) in
  let all = lazy (left "") in
  let rec go look found =
    Catalog.keep_pace w;
    let looked = source.documents () in
    if source.at_end () then Some (List.concat (List.rev found))
    else if looked < look then match source.next (Int.min at_once (look - looked)) with [] -> go look found | batch -> go look (batch :: found)
    else
      let last = Option.bind (match found with batch :: _ -> List.nth_opt batch (List.length batch - 1) | [] -> None) place in
      let all = Lazy.force all and left = Option.fold ~none:max_int ~some:left last in
      if last = None || looked * left > most * (all - left) then None else go (2 * looked) found
  in
  let found = go (Int.max 4 (most / 64)) [] in
  source.close ();
  found

let takes = Option.map (fun (columns : Column_way.t) -> columns.takes)

(* Only one for each group that the query finds, and the way to them, unless it takes less to follow the other plans; if that turned out late, with the way that
   was given up. [also] looks for more, and can give up as well. *)
let one_of_each (w : _ Catalog.work) c records ?collation ?(also = fun ~most:_ -> Some []) (q : Observer.query) single (usual, columns) =
  match Way.one_of_each w c records ?collation ?most:(takes columns) q.selector single ~other:usual with
  | Some ({ instead = Some (most, _); _ } as plan) -> (
    let way = Way.again w c plan in
    match Option.bind (jumping w records q.selector way ~most) (fun found -> Option.map (List.append found) (also ~most)) with
    | Some found -> Either.Left (way, found)
    | None -> Right (Some way))
  | _ -> Right None

(* For how many documents each of them stands: for all whose entries begin as its own does. There can be more of one group, if the first had a null
   where that does not say enough. If that is one of the values that make the group, each of them is there for itself. *)
let standing (w : _ Catalog.work) records selector (way : Way.t) (single : Grouping.single) =
  let spec = Option.fold ~none:Key.id ~some:(fun (index : Catalog.index) -> index.spec) (index_of way.plan) in
  let names = List.filteri (fun n _ -> n < way.plan.each) (List.map (fun (f : Key.field) -> f.name) spec.fields) in
  let decode = Raw.decode ~only:names and last = ref "" in
  fun raw ->
    let doc = decode raw in
    let value name = Option.value ~default:Bson.Null (Path.get doc name) in
    if List.exists (fun name -> List.mem name single.apart && value name = Null) single.by then 1
    else
      let start = Key.beginning spec way.plan.each doc in
      if String.equal start !last then 0
      else begin
        last := start;
        counted w records selector { way with plan = Plan.whole_group start way.plan } ~most:max_int
      end

(* one for each value of the field *)
let for_values (w : _ Catalog.work) c ?collation ~wanted selector key =
  let q = Observer.matching selector in
  match table w c q with
  | None -> Batches Seq.empty
  | Some records -> (
    let null = Matcher.both selector (Matcher.compile (Bson.doc [ (key, Bson.doc [ ("$type", Bson.str "null") ]) ])) in
    let also ~most = only_soon w (source w records null ~wanted:1 (Way.choose w c records null Sorter.none ~reading:true ~wanted:1)) ~skip:0 ~limit:1 ~most in
    let plans = plans ~wanted w c records q in
    match one_of_each w c records ?collation ~also q (Grouping.of_values key) plans with
    | Left (_, found) -> each (Seq.return found)
    | Right given_up -> following ?given_up w c records q plans)

(* As much of the documents as the first stage of a pipeline has to see. Each of them stands for one unless somebody can go on [counting]. If a calculation is
   [wanted], the columns of an index can take their place. *)
let for_groups ?most ?collation ?wanted ~counting (w : _ Catalog.work) c (q : Observer.query) pipeline =
  let single = if q.skip > 0 || q.limit > 0 then None else Aggregate.single pipeline q.order in
  match (table w c q, single) with
  | None, _ -> Batches Seq.empty
  | Some records, Some (single, comes) when counting || not single.counted -> (
    let in_order found = if comes = `Last then List.rev found else found and plans = plans ?most ?wanted w c records q in
    match one_of_each w c records ?collation q single plans with
    | Left (way, found) when single.counted ->
      let standing = standing w records q.selector way single in
      Batches (List.to_seq (in_order (List.map (fun raw -> (standing raw, [ raw ])) found)))
    | Left (_, found) -> each (Seq.return (in_order found))
    | Right given_up -> following ?most ?given_up w c records q plans)
  | Some records, _ -> following ?most w c records q (plans ?most ?wanted w c records q)

(* the documents themselves *)
let batches w c q = function
  | Along (records, way) -> follow w c records q way
  | Batches batches -> Seq.map snd batches
  | Buckets (records, way, asked, only) -> Unpacked.batches w asked ?only (follow w c records (Unpacked.of_buckets asked) way)
  | Columns (records, _, _) -> follow w c records q (way w c records q)

(* with what lies beside them, if somebody asks for it *)
let documents ?only ?collation ?near w c (q : Observer.query) pipeline =
  match (table w c q, Catalog.series w c) with
  | _, Some series when Option.is_some near -> from_near ?only w c series q (Option.get near)
  | _, Some series when in_parts q -> measured_in_parts ?only w c series q
  | _, Some series -> Chain.decoded (measured ?only w c series q)
  | Some records, None when q.scored ->
    let read = with_beside ?only q in
    Seq.map (fun (it : Text_reader.found) -> read ?score:it.score it.raw) (texts w c records q (way w c records q))
  | Some _, None when not (List.is_empty q.beside) ->
    let read = with_beside ?only q in Seq.concat_map (fun batch -> Seq.map read (List.to_seq batch)) (found w c q)
  | _ -> Chain.decoded ?only (batches w c q (for_groups ?collation ~counting:false w c q pipeline))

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
  let only = [ key ] and series = Catalog.series w c and q = { (Observer.matching selector) with collation } in
  let wanted : Calculation.wanted = Values path in
  let beginning = match series with Some series -> in_buckets ~only w c series q | None -> for_values w c ?collation ~wanted selector key in
  let alone batches = Distinct.values ?collation path (Chain.decoded ~only batches) in
  let value : Bson.t -> Bson.t = function Document [ (_, v) ] -> v | _ -> Null in
  let give t ~close:_ = in_order w ?collation (Seq.map value (Chain.decoded (Calculate.documents t))) in
  calculated w c q beginning ~wanted ~alone ~give

let most_weighed = 100_000

let weight (w : _ Catalog.work) c =
  let of_batch = List.fold_left (fun n (raw : Raw.t) -> n + raw.size) in
  let of_some = Seq.fold_left of_batch 0 (all_matching w c ~limit:most_weighed Matcher.all) in
  let all = Option.fold ~none:0 ~some:(Store.entries w.txn) (Catalog.table w c) in
  if all <= most_weighed then (of_some, true) else (int_of_float (float_of_int of_some /. float_of_int most_weighed *. float_of_int all), false)

let get (w : _ Catalog.work) c id ~give =
  Option.bind (Catalog.table w c) (fun records -> Option.map give (Option.bind (Place.find w c id) (Store.find w.txn records)))

let indexes w (c : Catalog.collection) =
  List.filter_map (fun (i : Catalog.index) -> if Catalog.usable w i && i.shown.name <> Key.id.name then Some i.shown else None) c.indexes

(* the first stages as a query of the collection *)
let first ?unique ~vars ?(sort = Bson.Document []) (find : Aggregate.find) =
  let sort = if find.sort = Bson.Document [] then sort else find.sort in
  Observer.query ~vars ?unique (Backend.query ~selector:find.selector ~sort ~skip:find.skip ?limit:find.limit ())

(* ---- the parts of a [$facet] ---------------------------------------------------------------------------------- *)

(* How a part takes the documents that somebody has read for several of them: it only counts them; or a calculation takes them, and what it has found goes
   through other stages; or a sort, and it is the first ones that do; or each of them does. *)
type taking = Counted of (int -> Bson.t list) * Aggregate.t | Calculated of Calculation.t * Aggregate.t | Sorted of Observer.query * Aggregate.t | Each

type part = { alone : Aggregate.t; taking : taking; minds : bool }

(* [sort] is the order in which the documents are to come, if they come in another one. *)
let taking ~(vars : Vars.t) ?sort ~is_series stages =
  match (Aggregate.counting stages, Aggregate.grouping stages) with
  | Some (counted, after), _ -> Counted (counted, after)
  | None, Some (front, by, after) ->
    Option.fold ~none:Each ~some:(fun asked -> Calculated (asked, after)) (Calculation.of_ (Grouped (front, by)) ?collation:vars.collation ())
  | None, None ->
    let find, rest = Aggregate.split stages in
    let q = first ~vars ?sort find in
    if is_series || Sorter.fields q.order = [] || not (Matcher.is_all q.selector) then Each else Sorted (q, rest)

(* What it costs a part to take one document, where it costs 5 to come to it: as much for OCaml to read some of its fields as to look at four of them. *)
let to_take part = match part.taking with Counted _ -> 0 | Calculated _ -> 2 | Sorted _ -> 3 | Each -> if Aggregate.paths part.alone = None then 60 else 20

(* Without an order that says nothing to it, but for one that somebody insists on. *)
let sort_of part ~(find : Aggregate.find) ?sort (q : Observer.query) =
  let sort = if find.sort = Bson.Document [] then sort else Some find.sort in
  if part.minds || Sorter.natural q.order then sort else None

(* what it asks for by itself *)
let by_itself ~vars ~(find : Aggregate.find) ?sort q part =
  first ~vars ?sort:(sort_of part ~find ?sort q) (fst (Aggregate.split ~conditions:[ find.selector ] part.alone))

(* and to read them by itself. To plan that can be a lot of work, and whoever asks for no more than all others has the [same] plan as they. *)
let to_read_alone (w : _ Catalog.work) c records ~vars ~find ?sort ~same q part =
  let its, rest = Aggregate.split part.alone in
  let wanted = Calculation.wanted rest in
  let { asked = q; usual; weight } =
    if its = { selector = Document []; sort = Document []; skip = 0; limit = None } then same part
    else weighed w c records (by_itself ~vars ~find ?sort q part)
  in
  if wanted = Some How_many && Matcher.is_all q.selector && w.hint = None then 0
  else
    match columns_for ?wanted w c records q weight with
    | Some columns -> columns.takes
    | None ->
      let found = Lazy.force weight.found and all = Lazy.force weight.takes in
      let taken = Int.min found (Observer.wanted q) in
      if wanted = Some How_many && usual.exact then found / 16
      else (if usual.sorted && taken > 0 then all / found * taken else all) + (taken * to_take part)

(* Which of them are to be read by themselves, for an index knows what they ask for, or a better way to it. The others share what is read once for all, and
   none does if that is not worth it for those that are left. Of parts that mind the order in which the documents come only one can go its own way, for all
   have to see the same one. To think about a part takes as long as to look at fifty documents. *)
let apart { weight; _ } parts ~to_read_alone =
  let found = Lazy.force weight.found and to_read = Lazy.force weight.takes in
  let shares = List.map (fun part -> found * to_take part) parts in
  let of_all = List.map (Fun.const false) parts and sum = List.fold_left ( + ) in
  if sum to_read shares < 1000 * List.length parts then of_all
  else
    let is_one = List.compare_length_with (List.filter (fun part -> part.minds) parts) 1 <= 0 in
    let alone = List.map (fun part -> if is_one || not part.minds then to_read_alone part else max_int) parts in
    let going = List.map2 ( > ) shares alone in
    let with_others = List.fold_left2 (fun n it (share, alone) -> n + if it then alone else share) to_read going (List.combine shares alone) in
    let is_only_one = List.compare_length_with (List.filter not going) 1 <= 0 in
    if is_one && (is_only_one || sum 0 alone <= with_others) then List.map (Fun.const true) parts else going

type shared = { parts : part list; together : weighed; going : bool list }

(* The documents come in an order only if a part minds it that does not sort them itself. That it cannot be done is told by one that sorts them. *)
let sharing (w : _ Catalog.work) c records ~vars ~find ?sort (q : Observer.query) (facets : Aggregate.facets) =
  let is_series = Option.is_some (Catalog.series w c) and sorted = Sorter.fields q.order <> [] in
  let can_part = (not is_series) && wants_all q && facets.steady in
  let part ?sort (_, alone) = { alone; taking = taking ~vars ?sort ~is_series alone; minds = Aggregate.minds_order ~sorted alone } in
  let parts ?sort () = List.map (part ?sort) facets.parts in
  let is_left part = part.minds && match part.taking with Sorted _ -> false | _ -> true in
  let by_themselves = if sorted && can_part then parts ~sort:find.Aggregate.sort () else [] in
  let is_told = Sorter.takes_all q.order || List.exists (fun part -> part.minds) by_themselves in
  let parts, asked =
    if by_themselves <> [] && is_told && not (List.exists is_left by_themselves) then (by_themselves, { q with order = Sorter.none }) else (parts (), q)
  in
  let together = weighed w c records asked in
  let in_any_order = lazy (if Sorter.fields asked.order = [] then together else weighed w c records { asked with order = Sorter.none }) in
  let same part = if part.minds then together else Lazy.force in_any_order in
  let going =
    if not can_part then List.map (Fun.const false) parts
    else apart together parts ~to_read_alone:(to_read_alone w c records ~vars ~find ?sort ~same q)
  in
  { parts; together; going }

(* A few of many are found without a look at the others: a $sample of a whole collection. *)
let some_by_chance (w : _ Catalog.work) c (find : Aggregate.find) (q : Observer.query) (n, after) =
  let is_plain = w.hint = None && not (q.scored || Observer.looks_beside q || Option.is_some (Catalog.series w c)) in
  match if is_plain && find = { selector = Document []; sort = Document []; skip = 0; limit = None } then Catalog.table w c else None with
  | Some records when n > 0 && n < Store.entries w.txn records / 20 ->
    let read keys =
      Option.iter (fun effort -> Effort.fetched effort n) w.effort;
      (List.filter_map (Store.find w.txn records) keys, after)
    in
    Option.map read (Store.some w.txn records n)
  | _ -> None

let without_hint (w : _ Catalog.work) f = if w.hint = None then f () else Catalog.accompanied w ?pace:w.pace ?effort:w.effort (fun _ -> f ())

let rec aggregate_over ?most ?into (w : _ Catalog.work) docs pipeline =
  (* nothing may be written once it reads *)
  Catalog.write_texts w;
  Aggregate.run ?most ~host:(host w) ?into pipeline docs

and host w =
  let below name = Option.map (Views.below w) (Catalog.find w name) in
  let indexes_of name =
    match below name with
    | Some (c, []) -> if Catalog.series w c = None then Key.id_in c.collation :: indexes w c else indexes w c
    | _ -> []
  in
  { run = other w; by_value = asked_by_value w; indexes = indexes_of; view = (fun name -> Option.fold ~none:[] ~some:snd (below name)); pace = w.pace }

(* One collation is for all that is read, whatever the other collections have. And each says of its own documents what is asked of any. An index that somebody
   insists on is for what the pipeline begins with, also if this is the same collection once more. *)
and other w ~(vars : Vars.t) name =
  let vars = { vars with meta = Scored.among (List.map fst vars.meta) Scored.of_records } in
  match Option.map (Views.below w) (Catalog.find w name) with
  | None ->
    fun ?asked _ stages into ->
      let pipeline = Aggregate.part ?asked ~vars stages in
      if Aggregate.is_near pipeline then Nearby.no_collection name else if Aggregate.is_by_text pipeline then without_texts name;
      ignore (aggregate_over ~into w Seq.empty pipeline)
  | Some (c, []) ->
    fun ?asked conditions stages into ->
      without_hint w (fun () -> ignore (aggregate ~is_part:true ~vars ~conditions ~into w c (Aggregate.part ?asked ~vars stages)))
  | Some (c, view) ->
    let view = Aggregate.compile ~vars ~indexes:(indexes w c) ~wanted:(List.map fst vars.meta) view in
    fun ?asked conditions stages into ->
      let own = Aggregate.part ~vars stages in
      if Aggregate.is_near own then Nearby.not_first ();
      if Aggregate.is_by_text own || List.exists Text_index.is_asked_in conditions then Text_index.not_first ();
      without_hint w (fun () -> ignore (aggregate ~is_part:true ~vars ~into w c (Aggregate.part ?asked ~after:(view, conditions) ~vars stages)))

(* Who has which value there: for many together, and for one by a query of its own. Each asks a view or a time series alone. So it does if an index can know
   something of the other conditions, for that can be better for some of the values. *)
and by_value w ~(vars : Vars.t) name ~at ?asked conditions =
  let query conditions =
    let selector = match conditions with [ one ] -> one | several -> Bson.Document [ ("$and", Array several) ] in
    first ~vars { selector; sort = Document []; skip = 0; limit = None }
  in
  let own = if conditions = [] then None else Some (query conditions).selector in
  let knows paths (spec : Key.spec) =
    match List.map (fun (f : Key.field) -> f.name) spec.fields with
    | first :: others when spec.wildcard = None -> List.mem first paths || (first = at && List.exists (fun name -> List.mem name paths) others)
    | _ -> true
  in
  let is_known (c : Catalog.collection) own =
    at <> "_id" && Option.fold ~none:true ~some:(fun paths -> List.exists (knows paths) (Key.id_in c.collation :: indexes w c)) (Matcher.paths own)
  in
  let below = Option.map (Views.below w) (Catalog.find w name) in
  match (below, Option.bind below (fun (c, _) -> Catalog.table w c)) with
  | Some (c, []), Some records when Option.is_none (Catalog.series w c) && not (Option.fold ~none:false ~some:(is_known c) own) ->
    let plan v = without_hint w (fun () -> planned w c records (query (Document [ (at, Document [ ("$eq", v) ]) ] :: conditions))) in
    let alone values = without_hint w (fun () -> List.concat (List.of_seq (found w c (query (Aggregate.who_has at values :: conditions))))) in
    Some (By_value.make w c records ?collation:vars.collation ?only:asked ?meets:(Option.map (meets w) own) ~plan (), alone)
  | _ -> None

and asked_by_value w ~vars name ~at ?asked conditions =
  let those (t, _) = { Aggregate.at_once = (fun () -> By_value.at_once t); find = By_value.find t } in
  Option.map those (by_value w ~vars name ~at ?asked conditions)

(* What fills in what documents refer to, if nothing else is to be done with them and an index leads to all of that. *)
and populated (w : _ Catalog.work) ~(vars : Vars.t) stages =
  let host = host w in
  let run stage docs = Aggregate.run ~host stage (List.to_seq docs) in
  let query projection = { (first ~vars { selector = Document []; sort = Document []; skip = 0; limit = None }) with projection } in
  (* each has its own memory, for it can still read what the one before it has made *)
  let with_memory f batches =
    let joined = Joined.create () in
    let (_ : unit -> unit) = Store.hold w.txn (fun () -> Joined.close joined) in
    f ~joined batches
  in
  let through : Populate.step -> _ = function
    | Match asks -> let meets = meets w asks in Some (Seq.map (List.filter meets))
    | Show projection -> Option.map (fun shown -> with_memory (Populate.shown (Shown.encode shown))) (Shown.of_query (query projection))
    | Join join ->
      let is_led = List.exists (Key.leads_to ?collation:vars.collation join.foreign) (host.indexes join.from) in
      if is_led then Option.map (fun (found, alone) -> with_memory (Populate.through join found ~alone ~run)) (by_value w ~vars join.from ~at:join.foreign [])
      else None
  in
  let rec all = function
    | [] -> Some Fun.id
    | step :: rest -> Option.bind (through step) (fun first -> Option.map (fun rest batches -> rest (first batches)) (all rest))
  in
  Option.bind (Populate.of_stages stages) all

(* What one reads for all of these parts, and what each has found of it. Those that calculate go through each document together. *)
and in_one_pass (w : _ Catalog.work) ~(vars : Vars.t) ~passing batches parts ~others =
  let run stages docs = aggregate_over w docs stages in
  let batches, are_few =
    if passing then (batches, false)
    else
      match all_if_few (Seq.map (fun batch -> (1, batch)) batches) with
      | Left found -> (Seq.return found, true)
      | Right batches -> (Seq.map snd batches, false)
  in
  let sorted (q : Observer.query) rest =
    let sort = Sort.create ~wanted:(Observer.wanted q) in
    let close = Store.hold w.txn (fun () -> Sort.close sort) in
    let key = let decode = Raw.decode ~only:(List.map fst (Sorter.fields q.order)) in fun raw -> Sort_key.of_document q.order (decode raw) in
    let take raw = if not (Sort.give sort raw q.order) then Sort.add sort raw ~key:(key raw) in
    let source =
      { next = (fun ?steps most -> Sort.next sort None ~most ?steps); pass = Some (fun most -> Sort.skip sort ~most); far = None;
        at_end = (fun () -> Sort.at_end sort); documents = Fun.const 0; spent = Fun.const 0; foretells = false; close }
    in
    let limit = limit_of q in
    let found () = run rest (Chain.decoded ?only:(Aggregate.paths rest) (some_of w source ~skip:q.skip ~limit ~at_once)) in
    ((fun batch -> List.iter take batch; true), found)
  in
  let counted made rest =
    let n = ref 0 in
    ((fun batch -> n := !n + List.length batch; true), fun () -> run rest (List.to_seq (made !n)))
  in
  let calculated asked rest =
    let t, close = begun w ?collation:vars.collation ~matches:(Fun.const true) asked in
    let give stages : Chain.found -> _ = function
      | Made docs -> run stages docs
      | Written batches -> run stages (Chain.decoded ?only:(Aggregate.paths stages) batches)
    in
    (t, fun () -> Chain.go_on ~hold:(Store.hold w.txn) ~pace:(fun () -> Catalog.keep_pace w) ~vars t ~close rest ~give)
  in
  let taker (number, part) =
    match part.taking with
    | Sorted (q, rest) -> Some (number, sorted q rest)
    | Counted (made, rest) -> Some (number, counted made rest)
    | _ -> None
  and calculation (number, part) =
    match part.taking with Calculated (asked, rest) when not are_few -> let t, found = calculated asked rest in Some (number, (asked, t, found)) | _ -> None
  in
  let takers = List.filter_map taker parts and calculations = List.filter_map calculation parts in
  let calculate, close =
    match calculations with
    | [] -> ([], ignore)
    | [ (_, (_, t, _)) ] -> ([ (fun batch -> Calculate.give ~passing t batch; true) ], ignore)
    | _ ->
      let common, sources = Common.for_ (List.map (fun (_, (asked, _, _)) -> asked) calculations) in
      let read () = List.iter2 (fun (_, (_, t, _)) source -> Calculate.read t source) calculations sources in
      ([ (fun batch -> Common.give ~passing common batch read; true) ], Store.hold w.txn (fun () -> Common.close common))
  in
  let left = List.filter_map (fun (n, _) -> if List.mem_assoc n takers || List.mem_assoc n calculations then None else Some n) parts in
  let decoded, found_by_others =
    if left = [] then ([], Fun.const [])
    else
      let others = others left in
      let decode = Raw.decode ?only:(Aggregate.paths others) and push, found = Aggregate.start ~host:(host w) others in
      ([ (fun batch -> List.for_all (fun raw -> push (decode raw)) batch) ], found)
  in
  let all = List.map (fun take -> (take, ref true)) (calculate @ decoded @ List.map (fun (_, (take, _)) -> take) takers) in
  let take_all batch =
    List.iter (fun (take, wants) -> if !wants then wants := take batch) all;
    List.exists (fun (_, wants) -> !wants) all
  in
  ignore (Seq.for_all take_all batches);
  close ();
  let of_others : Bson.t list list =
    match found_by_others () with [ Document found ] -> List.map (function _, Bson.Array docs -> docs | _ -> []) found | _ -> []
  in
  List.combine left of_others
  @ List.map (fun (n, (_, found)) -> (n, found ())) takers
  @ List.map (fun (n, (_, _, found)) -> (n, found ())) calculations

(* the document that a [$facet] makes *)
and in_facets (w : _ Catalog.work) c records ~vars ~find ?sort q (facets : Aggregate.facets) =
  let { parts; together = { asked; usual; _ }; going } = sharing w c records ~vars ~find ?sort q facets in
  let numbered = List.mapi (fun number (part, goes) -> (number, part, goes)) (List.combine parts going) in
  let of_all = List.filter_map (fun (number, part, goes) -> if goes then None else Some (number, part)) numbered in
  let found =
    if of_all = [] then []
    else
      let others left = facets.some (List.map (fun (number, _, _) -> List.mem number left) numbered) in
      let batches, passing =
        match Catalog.series w c with
        | Some series -> (measured ?only:(Aggregate.paths (others (List.map fst of_all))) w c series asked, true)
        | None -> (follow w c records asked (Way.followed w c asked.selector usual), false)
      in
      in_one_pass w ~vars ~passing batches of_all ~others
  in
  let alone (number, part, goes) =
    if goes then Some (number, aggregate ~is_part:true ~vars ~conditions:[ find.selector ] ?sort:(sort_of part ~find ?sort q) w c part.alone) else None
  in
  let found = List.sort (fun (a, _) (b, _) -> Int.compare a b) (found @ List.filter_map alone numbered) in
  Aggregate.of_facets (List.map2 (fun (name, _) (_, docs) -> (name, docs)) facets.parts found)

and aggregate ?most ?(is_part = false) ~vars ?conditions ?sort ?into ?written (w : _ Catalog.work) c pipeline =
  Catalog.write_texts w;
  if Aggregate.is_near pipeline && Catalog.table w c = None then Nearby.no_collection c.name;
  let series = Catalog.series w c in
  let is_measured name = Option.fold ~none:false ~some:(fun series -> Bucket_query.is_measured series name) series in
  if Option.is_some series then Aggregate.check_measurements ~is_measured pipeline;
  let find, rest = Aggregate.split ~host:(host w) ?conditions pipeline in
  (* the stages that are counted are those of the whole *)
  let effort = if is_part then None else w.effort in
  let rest = Option.fold ~none:rest ~some:(fun effort -> Effort.through effort rest) effort in
  let q = first ~unique:(fun () -> series = None) ~vars ?sort find in
  let q = { q with scored = q.scored || Aggregate.scored rest; beside = Aggregate.beside rest } in
  only_first w c q;
  let run stages docs = aggregate_over ?most ?into w docs stages in
  let came_together numbers = Option.iter (fun effort -> Effort.together effort (numbers ())) effort in
  let only = Aggregate.paths rest in
  let near = if series = None then None else Matcher.near q.selector in
  Option.iter (fun (near : Matcher.near) -> if not (is_measured near.field || has_place c near.field) then Plan.nothing_near ()) near;
  let near = if Unpacked.is_sorted q then None else near in
  let q = if Option.is_some series then { q with selector = Matcher.unordered q.selector } else q in
  let in_parts q = Option.is_some near || (Option.is_some series && in_parts q) in
  let facets = if Matcher.near q.selector <> None || is_text q || in_parts q then None else Aggregate.facets ~vars ~find rest in
  let drawn = Option.bind (Aggregate.sampled rest) (some_by_chance w c find q) in
  match Aggregate.counting rest with
  | _ when Option.is_some facets && Catalog.table w c <> None ->
    let facets = Option.get facets in
    let found = in_facets w c (Option.get (table w c q)) ~vars ~find ?sort q facets in
    (* each part has done for itself what comes before it, so who wants to know how many came to each of those stages has them counted once more *)
    let count effort =
      let own = Effort.make ~stages:true () in
      ignore (Catalog.accompanied w ?pace:w.pace ~effort:own ?hint:w.hint (fun w -> aggregate ~vars w c (Aggregate.up_to_facet pipeline)));
      Effort.together effort (List.map snd (Effort.stages own))
    in
    Option.iter (fun effort -> if Effort.counts_stages effort then count effort) effort;
    run facets.behind (Seq.return found)
  | Some (counted, after) when Matcher.near q.selector = None && Sorter.takes_all q.order ->
    let n = Int.max 0 (count w c ~most:(Observer.wanted q) q.selector - q.skip) in
    came_together (fun () -> [ n ]);
    run after (List.to_seq (counted n))
  | _ when Option.is_some drawn ->
    let raws, after = Option.get drawn in
    run after (Chain.decoded ?only:(Aggregate.paths after) (Seq.return raws))
  | _ -> (
    let beginning wanted =
      match series with
      | Some series -> in_buckets ?only w c series q
      | None -> for_groups ?collation:vars.collation ~wanted ~counting:true w c q rest
    in
    let alone batches = run rest (Chain.decoded ?only:(if series = None then only else None) batches) in
    (* what is only to be written, and which stages do that without looking at a document *)
    let writes stages =
      match written with
      | Some written when into = None && not (Option.fold ~none:false ~some:Effort.counts_stages effort) ->
        let through = if Aggregate.is_empty stages then Some Fun.id else populated w ~vars stages in
        Option.map (fun through batches -> Store.briefly w.txn (fun () -> Seq.iter written (limited_to most (through batches))); []) through
      | _ -> None
    in
    let left stages (found : Chain.found) =
      match found with
      | Written batches -> ( match writes stages with Some write -> write batches | None -> run stages (Chain.decoded ?only:(Aggregate.paths stages) batches))
      | Made docs -> run stages docs
    in
    match if in_parts q then None else Aggregate.grouping rest with
    | Some (front, by, after) ->
      let give t ~close =
        came_together (fun () -> List.map (fun (level, through) -> Calculate.arrived ~level ~through t) (Calculation.gates_before front));
        (* who counts the documents of each stage has all of them go through the ones behind it *)
        let few = if Option.fold ~none:false ~some:Effort.counts_stages effort then Some max_int else None in
        Chain.go_on ?few ~hold:(Store.hold w.txn) ~pace:(fun () -> Catalog.keep_pace w) ~vars t ~close after ~give:left
      in
      let wanted : Calculation.wanted = Grouped (front, by) in
      calculated w c q (beginning wanted) ~wanted ~alone ~give
    | None -> (
      let is_plain = series = None && near = None && not (q.scored || Observer.looks_beside q) in
      match if is_plain then writes rest else None with
      | Some write -> write (found w c q)
      | None -> run rest (documents ?only ?collation:vars.collation ?near w c q rest)))

(* what of the collection is asked *)
let asked w c (q : Observer.query) =
  Option.fold ~none:q ~some:(fun series -> Unpacked.of_buckets (ask_buckets c series { q with selector = Matcher.unordered q.selector })) (Catalog.series w c)

let plan w c ?single ?wanted (q : Observer.query) =
  let q = asked w c q in
  let of_ records =
    let { usual; weight; _ } = weighed w c records q in
    if Catalog.series w c <> None then usual
    else
      let columns =
        match (wanted : Calculation.wanted option) with
        | Some How_many -> columns_to_count w c records q.selector usual ~most:(Observer.wanted q)
        | _ -> columns_for ?wanted w c records q weight
      in
      match Option.bind single (Way.one_of_each w c records ?collation:q.collation ?most:(takes columns) q.selector ~other:usual) with
      | Some plan -> plan
      | None -> Option.fold ~none:usual ~some:(fun (columns : Column_way.t) -> columns.plan) columns
  in
  Option.map (fun records -> Way.shown (of_ records)) (table w c q)

(* the one for all parts that share it, or else that of the first part *)
let plan_facets w c ~vars ~find q facets =
  Option.bind (table w c q) (fun records ->
      let { parts; together; going } = sharing w c records ~vars ~find q facets in
      if List.for_all Fun.id going then
        let first = List.hd parts in
        let q = by_itself ~vars ~find q first and _, rest = Aggregate.split first.alone in
        plan w c ?single:(Option.map fst (Aggregate.single rest q.order)) ?wanted:(Calculation.wanted rest) q
      else Some (Way.shown together.usual))

let explain w c q =
  match table w c q with
  | None -> Bson.doc [ ("stage", Bson.str "EOF") ]
  | Some records -> Way.explain w c records (planned w c records (asked w c q))
