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

let rec successor s =
  match String.length s with
  | 0 -> None
  | n when s.[n - 1] = '\255' -> successor (String.sub s 0 (n - 1))
  | n -> Some (String.sub s 0 (n - 1) ^ String.make 1 (Char.chr (Char.code s.[n - 1] + 1)))

type entries = { keys : string list; arrays : int list; cut : bool }

let encoded (spec : Key.spec) values =
  let encode (f : Key.field) v = let e = Key_codec.encode v in if f.down then Key_codec.complement e else e in
  match (spec.fields, values) with [ f ], [ v ] -> encode f v | fields, _ -> String.concat "" (List.map2 encode fields values)

let key spec values = shorten (encoded spec values)

let entries (index : Catalog.index) doc =
  let cut = ref false in
  let key values =
    let s = encoded index.spec values in
    if String.length s > longest then (cut := true; shorten s) else s
  in
  let keys = List.sort_uniq String.compare (List.map key (Key.of_document index.spec doc)) in
  { keys; arrays = Key.arrays index.spec doc; cut = !cut }

let untouched (index : Catalog.index) before after =
  let same name = match (Bson.get before name, Bson.get after name) with Some a, Some b -> a == b | None, None -> true | _ -> false in
  index.spec.partial = None && List.for_all (fun (f : Key.field) -> same f.path.name) index.spec.fields
