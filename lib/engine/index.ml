open Query

(* LMDB takes keys of up to 1982 bytes with the smallest pages it uses. A key has two parts, what is indexed and the id. *)
let longest = 1400
let longest_id = 500
let hash = 16

let cut_to most s = String.sub s 0 (most - hash) ^ Digest.BLAKE128.string s
let shorten s = if String.length s > longest then cut_to longest s else s

let id ?collation v =
  Id.check v;
  let s = Key_codec.encode (Collation.entry collation v) in
  if String.length s > longest_id then cut_to longest_id s else s

(* A key that was not cut can have just this length, which costs it nothing but the use of the order. *)
let id_is_cut s = String.length s = longest_id

(* Of a key as it is here, the bytes that are the values themselves for sure. One that has so many may have lost its end. *)
let whole (type i) (source : i Plan.source) = (match source with Records -> longest_id | Entries _ -> longest) - hash

type entries = { keys : string list; arrays : int list; cut : bool }

let entries spec doc =
  let { Key.keys; arrays } = Key.entries spec doc in
  let cut = List.exists (fun s -> String.length s >= whole (Entries ())) keys in
  { keys = (if cut then List.sort_uniq String.compare (List.map shorten keys) else keys); arrays; cut }

(* The beginning of what was cut is all that a bound can speak of, and several bounds can begin alike. *)
let fit (scan : _ Plan.scan) =
  let most = whole scan.source in
  let long s = String.length s > most in
  let cut (r : Plan.range) =
    Bounds.Between
      ( (if long r.lo then String.sub r.lo 0 most else r.lo),
        match r.hi with Some hi when long hi -> Key_codec.successor (String.sub hi 0 most) | hi -> hi )
  in
  let is_long (r : Plan.range) = long r.lo || Option.fold ~none:false ~some:long r.hi in
  if List.exists (fun run -> List.exists is_long (Plan.all_ranges run)) scan.runs then
    let ranges = Bounds.union (List.concat_map (fun run -> List.map cut (Plan.all_ranges run)) scan.runs) in
    { scan with points = false; backwards = false; once = true; certain = false; runs = [ { prefix = 0; ranges = List.map Plan.range ranges; inside = [] } ] }
  else scan

(* In a key that was cut the place can be missing, and then all that begin alike have to be looked at. *)
let without_places (n : _ Plan.nearest) =
  let is_long (r : Plan.range) = String.length r.lo + Cell.size > whole (Entries n.index) in
  if List.exists is_long n.begins then
    let runs = [ { Plan.prefix = 0; ranges = n.begins; inside = [] } ] in
    Some { Plan.source = Entries n.index; runs; points = false; values = []; backwards = false; once = true; certain = false; expected = None }
  else None

let rec fitting (plan : _ Plan.t) =
  match Option.bind plan.nearest without_places with
  | Some scan -> fitting { plan with nearest = None; scans = [ scan ]; sorted = false; exact = false }
  | None -> fitting_scans plan

and fitting_scans (plan : _ Plan.t) =
  let scans = List.map fit plan.scans in
  let fits = List.for_all2 ( == ) scans plan.scans in
  { plan with scans; merged = plan.merged && fits; sorted = plan.sorted && fits; exact = plan.exact && fits;
    instead = Option.map (fun (most, other) -> (most, lazy (fitting (Lazy.force other)))) plan.instead;
    text = Option.map (fun (s : _ Plan.searched) -> { s with others = Option.map (fun (selector, other) -> (selector, fitting other)) s.others }) plan.text }
