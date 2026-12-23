let longest = 255
let hash = 16
let shorten stem = if String.length stem <= longest then stem else String.sub stem 0 (longest - hash) ^ Digest.BLAKE128.string stem

(* No text has a zero byte. *)
let of_stem stem = shorten stem ^ "\000"

let key ~stem ~form =
  let form = if String.length form <= longest then form else String.sub form 0 longest in
  let own = String.length stem in
  if String.starts_with ~prefix:stem form then of_stem stem ^ "\001" ^ String.sub form own (String.length form - own) else of_stem stem ^ "\002" ^ form

let stem key = String.sub key 0 (String.index key '\000')

module Set = Set.Make (String)

(* A few are looked for where they lie. *)
let is_of_one stems =
  if Set.cardinal stems <= 16 then
    let stems = List.map of_stem (Set.elements stems) in
    fun key -> List.exists (fun stem -> String.starts_with ~prefix:stem key) stems
  else
    let stems = Set.map shorten stems in
    fun key -> Set.mem (stem key) stems

(* From [first] on, and two bytes further from [gap] on, where the stem ends. *)
type form = { key : string; first : int; gap : int; length : int }

let whole text = { key = text; first = 0; gap = max_int; length = String.length text }

let form ?(from = 0) ?upto key =
  let upto = match upto with Some upto -> upto | None -> String.length key in
  match String.rindex_from_opt key (upto - 1) '\000' with
  | Some stem when stem < upto - 1 ->
    if key.[stem + 1] = '\001' then { key; first = from; gap = stem; length = upto - from - 2 } else { key; first = stem + 2; gap = max_int; length = upto - stem - 2 }
  | _ -> Varint.malformed ()

let length form = form.length

(* whether the key goes on with the part from its byte [i] on *)
let rec goes_on key place gap part i =
  i = String.length part
  || String.unsafe_get key (if place < gap then place else place + 2) = String.unsafe_get part i && goes_on key (place + 1) gap part (i + 1)

let has { key; first; gap; length } ~at part = at >= 0 && at + String.length part <= length && goes_on key (first + at) gap part 0

(* No letter begins like this. *)
let odd = "\255"
