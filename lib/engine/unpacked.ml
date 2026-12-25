open Query
open Burrow_raw

type t = { series : Kind.series; q : Observer.query; buckets : Observer.query; surely : Matcher.t; in_order : bool }

let is_sorted (q : Observer.query) = Sorter.fields q.order <> []

let all ?(order = Sorter.none) selector : Observer.query = { (Observer.matching selector) with order; collation = Sorter.collation order }

let ask series (q : Observer.query) =
  Matcher.check_unordered q.selector;
  let order = if is_sorted q then Bucket_query.order series q.order else Some q.order in
  { series; q; buckets = all ?order (Bucket_query.maybe series q.selector); surely = Bucket_query.surely series q.selector; in_order = order <> None }

let of_buckets t = t.buckets

(* ---- one bucket ------------------------------------------------------------------------------------- *)

let head = Raw.decode ~only:[ "_id"; "control"; "meta" ]
let both a b = match (a, b) with Some a, Some b -> Some (List.sort_uniq String.compare (a @ b)) | _ -> None

(* how to read those that match out of one, with these of their fields and those that the selector asks *)
let reading (w : _ Catalog.work) t ?only () =
  let area = Columns.area () in
  let close = Store.hold w.txn (fun () -> Columns.close area) in
  let test = Some (Raw.test t.q.selector) and with_asked = both only (Matcher.paths t.q.selector) in
  let read ~head bucket =
    Catalog.keep_pace w;
    let packed = Bucket.packed t.series ~rows:(Bucket.count_in head) in
    if Matcher.matches t.surely head then Columns.documents area bucket packed ?only None
    else List.filter (fun (raw : Raw.t) -> raw.sure || Matcher.matches t.q.selector (Raw.decode raw)) (Columns.documents area bucket packed ?only:with_asked test)
  in
  (read, close)

let is_sure t bucket = Matcher.matches t.surely (head bucket)

let documents w series bucket =
  let read, close = reading w (ask series (all Matcher.all)) () in
  let found = List.map Raw.decode (read ~head:(head bucket) bucket) in
  close ();
  found

let raw w series ?collation bucket =
  let head = head bucket in
  Raw_bucket.made series ?collation ~id:(Option.get (Bson.get head "_id")) (Bson.get head "meta") (documents w series bucket)

(* For a calculation, which has the selector as its test. A collation has letters that C hears of from that only. *)
let for_calculating t ?only () =
  let of_bucket selector = if t.q.collation = None && not (Matcher.is_all t.q.selector) then Some (Raw.test selector) else None in
  Bucket.for_calculating t.series ?maybe:(of_bucket t.buckets.selector) ?surely:(of_bucket t.surely) ?only:(both only (Matcher.paths t.q.selector)) ()

(* ---- all of them ---------------------------------------------------------------------------------------- *)

let batches w t ?only buckets () =
  let read, close = reading w t ?only () in
  let of_batch batch = Seq.map (fun bucket -> read ~head:(head bucket) bucket) (List.to_seq batch) in
  Seq.append (Seq.concat_map of_batch buckets) (fun () -> close (); Seq.Nil) ()

let count w t ~most buckets =
  let read, close = reading w t ~only:[] () in
  let of_bucket bucket = let head = head bucket in if Matcher.matches t.surely head then Bucket.count_in head else List.length (read ~head bucket) in
  let rec go n buckets =
    match if n >= most then Seq.Nil else buckets () with
    | Seq.Nil -> close (); Int.min n most
    | Cons (batch, buckets) -> go (List.fold_left (fun n bucket -> n + of_bucket bucket) n batch) buckets
  in
  go 0 buckets

(* ---- in parts, and in order ---------------------------------------------------------------------------------

   Each bucket is a run, sorted by itself. The first of all runs is due when no bucket that is still to come can have anything before it. *)

type run = { key : string; number : int; document : string; behind : (string * string) list }

let in_front a b = match String.compare a.key b.key with 0 -> Int.compare a.number b.number | c -> c

module Front = Set.Make (struct type t = run let compare = in_front end)

type 'place stage = Beginning | Behind of 'place | At_end
type 'place rest = { front : Front.t; runs : int; due : string option; stage : 'place stage; skip : int; left : int; given : int }
type 'place source = { read : 'a. 'place option -> most:int -> (Raw.t -> 'a) -> 'a list * 'place option }

let beginning (q : Observer.query) =
  { front = Front.empty; runs = 0; due = Some ""; stage = Beginning; skip = q.skip; left = (if q.limit = 0 then max_int else q.limit); given = 0 }

let add_run rest = function
  | [] -> rest
  | (key, document) :: behind -> { rest with front = Front.add { key; number = rest.runs; document; behind } rest.front; runs = rest.runs + 1 }

let held rest =
  let one n (key, document) = n + 88 + String.length key + String.length document in
  Front.fold (fun run n -> List.fold_left one (one n (run.key, run.document)) run.behind) rest.front 0

let by_key (a, _) (b, _) = String.compare a b

(* the first key that a measurement can have in this bucket or in one that comes after it *)
let earliest t bucket =
  let order = t.buckets.order in
  let bound (name, _) (v, down) =
    if name <> "_id" then (v, down)
    else let from = Bucket.time_of v in (Bson.Date (if down then Bucket.later from (Bucket.span t.series) else from), down)
  in
  Sort_key.of_values (List.map2 bound (Sorter.fields order) (Sorter.keys order (head bucket)))

let read_on t source run ~most rest place =
  let runs, place = source.read place ~most run in
  let rest = List.fold_left add_run rest runs in
  match place with
  | Some place when not (is_sorted t.q) -> { rest with stage = Behind place }
  | None -> { rest with stage = At_end; due = None }
  | Some behind -> (
    match source.read place ~most:1 (earliest t) with
    | due :: _, _ -> { rest with stage = Behind behind; due = Some due }
    | [], _ -> { rest with stage = At_end; due = None })

(* in an order that says nothing of buckets *)
let read_all (q : Observer.query) source run rest =
  let best = Best.make (Observer.wanted q) by_key and all = ref [] in
  let add = if q.limit = 0 then fun found -> all := List.rev_append found !all else List.iter (Best.add best) in
  let rec go place =
    let runs, place = source.read place ~most:64 run in
    List.iter add runs;
    if place <> None then go place
  in
  go None;
  { (add_run rest (if q.limit = 0 then List.stable_sort by_key (List.rev !all) else Best.list best)) with stage = At_end; due = None }

(* what [document] makes of a measurement goes with its key, and that is empty where there is no order *)
let run_of w t ?only ~document () =
  let sorts_by = List.map fst (Sorter.fields t.q.order) in
  let decode = Raw.decode ~only:sorts_by in
  let read, close = reading w t ?only:(both only (Some sorts_by)) () in
  let run bucket =
    let found = read ~head:(head bucket) bucket in
    if is_sorted t.q then List.stable_sort by_key (List.map (fun raw -> (Sort_key.of_document t.q.order (decode raw), document raw)) found)
    else List.map (fun raw -> ("", document raw)) found
  in
  (run, close)

let next w t ?(most = max_int) ?only ~source ~document ~from ~docs ~bytes () =
  let run_of, close = run_of w t ?only ~document () in
  let taken = ref [] and n = ref 0 and used = ref 0 and at_once = ref 1 in
  let has_room document = !n < docs && (!n = 0 || !used + String.length document <= bytes) in
  let take document = taken := document :: !taken; incr n; used := !used + String.length document in
  let is_due rest run = match rest.due with None -> true | Some due -> String.compare run.key due <= 0 in
  let is_first rest run = is_due rest run && Option.fold ~none:true ~some:(fun other -> in_front run other < 0) (Front.min_elt_opt rest.front) in
  let rec go rest =
    match (Front.min_elt_opt rest.front, rest.stage) with
    | _ when rest.left = 0 -> None
    | Some run, _ when is_due rest run -> along { rest with front = Front.remove run rest.front } run
    | _, At_end -> None
    | _, Beginning when not t.in_order -> go (read_all t.q source run_of rest)
    | _, stage ->
      let now = !at_once in
      at_once := Int.min 64 (2 * now);
      go (read_on t source run_of ~most:now rest (match stage with Behind place -> Some place | Beginning | At_end -> None))
  (* [run] is the first, and in nobody's way *)
  and along rest run =
    if rest.given >= most then Refused.refuse 292 "more than %d documents for one query" most;
    if rest.skip > 0 then on { rest with skip = rest.skip - 1 } run
    else if rest.left > 0 && has_room run.document then begin
      take run.document;
      on { rest with left = (if rest.left = max_int then max_int else rest.left - 1); given = rest.given + 1 } run
    end
    else if rest.left = 0 then None
    else Some { rest with front = Front.add run rest.front }
  and on rest run =
    match run.behind with
    | [] -> go rest
    | (key, document) :: behind ->
      let run = { run with key; document; behind } in
      if is_first rest run then along rest run else go { rest with front = Front.add run rest.front }
  in
  let rest = go from in
  close ();
  (List.rev !taken, rest)
