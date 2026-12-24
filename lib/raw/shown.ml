open Query

(* C reads the first two. *)
type t = { projection : Projection.t; places : Selector.test list; names : string list option; show : Bson.t -> Bson.t } [@@warning "-unused-field"]

external encoded : t -> Raw.t -> string = "burrow_shown_encode"
external decoded : string array -> t -> Raw.t -> Bson.t = "burrow_shown_decode"

let of_query (q : Observer.query) =
  let places = if Projection.positional q.projection then Matcher.places q.selector else [] in
  let asked = Projection.asked q.projection @ List.map (fun test -> Selector.Within test) places in
  if q.scored || not (Projection.copies q.projection && List.for_all Raw.is_shallow asked) then None
  else Some { projection = q.projection; places; names = Projection.names q.projection; show = Observer.project q }

let encode t raw = match encoded t raw with "" -> Limits.encode_made (t.show (Raw.decode raw)) | text -> text

(* no more fields than there are names, also if one of these comes twice *)
let[@tail_mod_cons] rec as_many names fields = match (names, fields) with _ :: names, field :: fields -> field :: as_many names fields | _ -> []

let decode t raw : Bson.t =
  match t.names with
  | Some only -> ( match Raw.decode ~only raw with Document fields when List.compare_lengths fields only > 0 -> Document (as_many only fields) | doc -> doc)
  | None -> ( match decoded Raw.names t raw with Null -> t.show (Raw.decode raw) | doc -> doc)
