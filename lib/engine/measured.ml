open Query

let data = "data"

(* where a field of the index is in a measurement, if it is one of that *)
let own (f : Key.field) = if f.path.name = data then f.path.rest else None

let is_one (spec : Key.spec) = List.exists (fun f -> own f <> None) spec.fields
let arrays (spec : Key.spec) = List.map (fun f -> if own f = None then 0 else 1) spec.fields

type t = { common : (string * Bson.t) list; rows : string; count : int }

(* MongoDB takes only points here, and has numbers of its own for all else. *)
let check_place v =
  match Geojson.read v with
  | At (x, y) -> if not (Globe.is_on x y) then Refused.refuse 167551 "Can't extract geo keys: Longitude/latitude is out of bounds, lng: %g lat: %g" x y
  | Figures _ -> Refused.refuse 183493 "Time-series collections '2dsphere' indexes only support point data"
  | exception Geojson.No_place why -> Refused.refuse 183934 "Can't extract geo keys: %s" why

let check_places (spec : Key.spec) row =
  List.iter (fun (f : Key.field) -> if f.is_place then Option.iter (fun path -> List.iter check_place (Placed.given path row)) (own f)) spec.fields

let common ~id meta = ("_id", id) :: Option.to_list (Option.map (fun meta -> ("meta", meta)) meta)

let of_bucket (spec : Key.spec) doc =
  let bucket = Bucket.of_document doc in
  let only = List.filter_map (fun f -> Option.map (fun (path : Path.t) -> path.name) (own f)) spec.fields in
  let rows = Burrow_raw.Columns.rows ~only bucket.columns ~rows:bucket.count in
  { common = common ~id:bucket.id bucket.meta; rows; count = bucket.count }

let of_new ~id meta (measurements : Bucket.measurement list) =
  let size = List.fold_left (fun n (m : Bucket.measurement) -> n + 2 + String.length m.encoded) 5 measurements in
  let b = Buffer.create size in
  Buffer.add_int32_le b (Int32.of_int size);
  List.iter (fun (m : Bucket.measurement) -> Buffer.add_string b "\003\000"; Buffer.add_string b m.encoded) measurements;
  Buffer.add_char b '\000';
  { common = common ~id meta; rows = Buffer.contents b; count = List.length measurements }

let count t = t.count

let entries spec { common; rows; _ } =
  let add (all : Index.entries) (_, row) =
    check_places spec row;
    let one = Index.entries spec (Bson.Document (common @ [ (data, row) ])) in
    { all with keys = List.rev_append one.keys all.keys; arrays = Index.join one.arrays all.arrays; cut = all.cut || one.cut }
  in
  let all = List.fold_left add Index.nothing (Bson.fields (Codec.decode rows)) in
  { all with keys = List.sort_uniq String.compare all.keys }

let take filling spec ~id { common; rows; _ } = Burrow_raw.Filling.take_rows filling spec ~id ~common:(Codec.encode (Document common)) rows
