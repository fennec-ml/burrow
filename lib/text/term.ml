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

let form key =
  let stem = String.index key '\000' in
  let rest = String.sub key (stem + 2) (String.length key - stem - 2) in
  if key.[stem + 1] = '\001' then String.sub key 0 stem ^ rest else rest

(* No letter begins like this. *)
let odd = "\255"
