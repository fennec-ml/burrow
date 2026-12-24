open Query

(* C reads the first two. If only some top-level fields are left, it is [some] that decodes these. *)
type t = { projection : Projection.t; places : Selector.test list; some : (Raw.t -> Bson.t) option; show : Bson.t -> Bson.t } [@@warning "-unused-field"]

external encoded : t -> Raw.t -> string = "burrow_shown_encode"
external decoded : string array -> t -> Raw.t -> Bson.t = "burrow_shown_decode"

(* no more fields than there are names, also if one of these comes twice *)
let[@tail_mod_cons] rec as_many names fields = match (names, fields) with _ :: names, field :: fields -> field :: as_many names fields | _ -> []

let some_of names =
  let decode = Raw.decode ~only:names in
  fun raw : Bson.t -> match decode raw with Document fields when List.compare_lengths fields names > 0 -> Document (as_many names fields) | doc -> doc

let of_query (q : Observer.query) =
  let places = if Projection.positional q.projection then Matcher.places q.selector else [] in
  let asked = Projection.asked q.projection @ List.map (fun test -> Selector.Within test) places in
  if Observer.looks_beside q || not (Projection.copies q.projection && List.for_all Raw.is_shallow asked) then None
  else Some { projection = q.projection; places; some = Option.map some_of (Projection.names q.projection); show = Observer.project q }

let encode t raw = match encoded t raw with "" -> Limits.encode_made (t.show (Raw.decode raw)) | text -> text

let decode t raw =
  match t.some with
  | Some decode -> decode raw
  | None -> ( match decoded Raw.names t raw with Null -> t.show (Raw.decode raw) | doc -> doc)
