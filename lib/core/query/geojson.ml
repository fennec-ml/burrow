type t = At of float * float | Figures of Area.figure list

exception No_place of string

let wrong format = Printf.ksprintf (fun why -> raise (No_place why)) format
let kind = Option.fold ~none:"missing" ~some:Schema.type_name
let shown = Bson.to_string

(* ---- a pair of numbers: the first two of an array or of a document's fields ------------------------------- *)

let first_two : Bson.t -> Bson.t option * Bson.t option = function
  | Array (a :: b :: _) | Document ((_, a) :: (_, b) :: _) -> (Some a, Some b)
  | Array [ a ] | Document [ (_, a) ] -> (Some a, None)
  | _ -> (None, None)

let pair (v : Bson.t) =
  match first_two v with
  | Some a, Some b when Num.is_number a && Num.is_number b -> (
    match (Bson.as_float a, Bson.as_float b) with
    | Some x, Some y when Float.is_finite x && Float.is_finite y -> (x, y)
    | _ -> wrong "Point coordinates must be finite numbers")
  | a, b -> (
    match v with
    | Array _ | Document _ -> wrong "Point must only contain numeric elements, instead got type %s" (kind (if Option.fold ~none:false ~some:Num.is_number a then b else a))
    | v -> wrong "Point must be an array or object, instead got type %s" (Schema.type_name v))

(* ---- the parts of GeoJSON ------------------------------------------------------------------------------------ *)

let position v =
  let lng, lat = pair v in
  if Globe.is_on lng lat then (lng, lat) else wrong "Longitude/latitude is out of bounds, lng: %s lat: %s" (Num.float_to_string lng) (Num.float_to_string lat)

let corner v = let lng, lat = position v in Globe.point lng lat

let elements name : Bson.t option -> Bson.t list = function
  | Some (Array l) -> l
  | v -> wrong "%s must be an array, instead got type %s" name (kind v)

let parts name f v = match elements name v with [] -> wrong "%s must have at least 1 element" name | l -> List.map f l

(* a corner that is given twice in a row is one *)
let corners name v =
  let add l v = let p = corner v in match l with q :: _ when Globe.same p q -> l | _ -> p :: l in
  Array.of_list (List.rev (List.fold_left add [] (elements name (Some v))))

let line v =
  let l = corners "LineString coordinates" v in
  if Array.length l < 2 then wrong "GeoJSON LineString must have at least 2 vertices, instead got %d vertices: %s" (Array.length l) (shown v);
  Area.figure (Line l)

let ring v =
  let l = corners "Polygon coordinates" v in
  let last = Array.length l - 1 in
  if last < 0 then wrong "Loop has no vertices: %s" (shown v);
  if last > 0 && not (Globe.same l.(0) l.(last)) then wrong "Loop is not closed, first vertex does not equal last vertex: %s" (shown v);
  if last < 3 then wrong "Loop must have at least 3 different vertices, %d unique vertices were provided: %s" (max 1 last) (shown v);
  Array.sub l 0 last

let polygon ?as_drawn (v : Bson.t) =
  let rings = match v with Array [] -> wrong "Polygon has no loops." | v -> List.map ring (elements "Polygon coordinates" (Some v)) in
  if as_drawn <> None && List.compare_length_with rings 1 > 0 then
    wrong "Only one simple loop is allowed in a big polygon, instead provided %d loops: %s" (List.length rings) (shown v);
  let figure = Area.figure (Shape.polygon ?as_drawn rings) in
  (match figure.shape with
  | Polygon rings -> Option.iter (fun why -> wrong "%s: %s" why (shown v)) (Flaw.find rings (Lazy.force figure.pieces))
  | Point _ | Line _ -> ());
  figure

(* whether the direction in which a polygon is drawn says what is inside of it *)
let is_strict v =
  match Bson.get v "crs" with
  | None -> false
  | Some (Document _ as crs) -> (
    if Bson.get_string crs "type" <> Some "name" then wrong "GeoJSON CRS must have field \"type\": \"name\"";
    let about = match Bson.get crs "properties" with Some (Document _ as d) -> d | v -> wrong "CRS must have field \"properties\" which is an object, instead got type %s" (kind v) in
    match Bson.get about "name" with
    | Some (String ("urn:ogc:def:crs:OGC:1.3:CRS84" | "EPSG:4326")) -> false
    | Some (String "urn:x-mongodb:crs:strictwinding:EPSG:4326") -> true
    | Some (String name) -> wrong "Unknown CRS name: %s" name
    | v -> wrong "In CRS, \"properties.name\" must be a string, instead got type %s" (kind v))
  | Some v -> wrong "GeoJSON CRS must be an object, instead got type %s" (Schema.type_name v)

(* the type of a point may be left out in a query *)
let point v =
  if is_strict v then wrong "Strict winding order CRS is only supported by polygon";
  match (Bson.get v "type", Bson.get v "coordinates") with
  | (None | Some (String "Point")), Some c -> position c
  | (None | Some (String "Point")), None -> wrong "Point must be an array or object, instead got type missing"
  | _ -> wrong "Expected geojson geometry with type Point: %s" (shown v)

let rec figures ~big v =
  let coordinates = Bson.get v "coordinates" and is_strict = is_strict v in
  let one f = [ f (Option.value ~default:Bson.Null coordinates) ] in
  let several name f = parts (name ^ " coordinates") f coordinates in
  match Option.value ~default:"" (Bson.get_string v "type") with
  | "Polygon" when is_strict -> if big then one (polygon ~as_drawn:true) else wrong "can't index geometry with strict winding order: %s" (shown v)
  | _ when is_strict -> wrong "Strict winding order CRS is only supported by polygon"
  | "Point" -> let x, y = point v in [ Area.figure (Point (Globe.point x y)) ]
  | "LineString" -> one line
  | "Polygon" -> one polygon
  | "MultiPoint" -> several "MultiPoint" (fun p -> Area.figure (Point (corner p)))
  | "MultiLineString" -> several "MultiLineString" line
  | "MultiPolygon" -> several "MultiPolygon" polygon
  | "GeometryCollection" ->
    let part = function
      | Bson.Document _ as v when Bson.get_string v "type" = Some "GeometryCollection" -> wrong "GeometryCollections cannot be nested: %s" (shown v)
      | Document _ as v -> figures ~big v
      | v -> wrong "Element of \"geometries\" must be an object, instead got type %s: %s" (Schema.type_name v) (shown v)
    in
    List.concat_map Fun.id (parts "GeometryCollection geometries" part (Bson.get v "geometries"))
  | _ -> wrong "unknown GeoJSON type: %s" (shown v)

let kinds = [ "Point"; "LineString"; "Polygon"; "MultiPoint"; "MultiLineString"; "MultiPolygon"; "GeometryCollection" ]

let read ?(big = false) (v : Bson.t) =
  let is_number = Option.fold ~none:false ~some:Num.is_number and a, b = first_two v in
  match (v, Bson.get_string v "type") with
  | Document _, Some "Point" -> let x, y = point v in At (x, y)
  | Document _, Some kind when List.mem kind kinds -> Figures (figures ~big v)
  | Document _, _ when not (is_number a && is_number b) -> wrong "unknown GeoJSON type: %s" (shown v)
  | (Document _ | Array _), _ -> let x, y = pair v in At (x, y)
  | v, _ -> wrong "geo element must be an array or object: %s" (shown v)
