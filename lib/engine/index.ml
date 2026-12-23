open Query

(* LMDB takes keys of up to 1982 bytes with the smallest pages it uses. A key has two parts, what is indexed and the id. *)
let longest = 1400
let longest_id = 500
let hash = 16

let cut_to most s = String.sub s 0 (most - hash) ^ Digest.BLAKE128.string s
let shorten s = if String.length s > longest then cut_to longest s else s

let id v =
  Id.check v;
  let s = Key_codec.encode v in
  if String.length s > longest_id then cut_to longest_id s else s

(* A key that was not cut can have just this length, which costs it nothing but the use of the order. *)
let id_is_cut s = String.length s = longest_id

type entries = { keys : string list; opened : bool; cut : bool }

let entries spec doc =
  let { Key.keys; opened } = Key.entries spec doc in
  let cut = List.exists (fun s -> String.length s > longest) keys in
  { keys = (if cut then List.sort_uniq String.compare (List.map shorten keys) else keys); opened; cut }

(* The beginning of what was cut is all that a bound can speak of, and several bounds can begin alike. *)
let fit (scan : _ Plan.scan) =
  let most = (match scan.source with Records -> longest_id | Entries _ -> longest) - hash in
  let long s = String.length s > most in
  let cut (r : Plan.range) : Plan.range =
    { lo = (if long r.lo then String.sub r.lo 0 most else r.lo);
      hi = (match r.hi with Some hi when long hi -> Key_codec.successor (String.sub hi 0 most) | hi -> hi) }
  in
  let is_long (r : Plan.range) = long r.lo || Option.fold ~none:false ~some:long r.hi in
  if List.exists (fun (r : Plan.run) -> List.exists is_long r.ranges) scan.runs then
    let ranges = List.concat_map (fun (r : Plan.run) -> List.map cut r.ranges) scan.runs in
    { scan with backwards = false; runs = [ { prefix = 0; ranges = Plan.union ranges } ] }
  else scan

let is_id (r : Plan.range) = String.length r.lo < longest_id - hash && Plan.is_point r
