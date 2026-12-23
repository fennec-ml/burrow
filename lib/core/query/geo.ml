let number v = Bson.as_float v

(* [x, y], {lng: x, lat: y}, or a GeoJSON point *)
let as_point (v : Bson.t) =
  let pair a b = match (number a, number b) with Some x, Some y -> Some (x, y) | _ -> None in
  match v with
  | Array [ a; b ] -> pair a b
  | Document [ ("type", String "Point"); ("coordinates", Array [ a; b ]) ] -> pair a b
  | Document ((_, a) :: (_, b) :: _) -> pair a b
  | _ -> None

let plane (x1, y1) (x2, y2) = Float.hypot (x1 -. x2) (y1 -. y2)

(* ---- the sphere: points are unit vectors ------------------------------------------------ *)

type vector = { x : float; y : float; z : float }

let earth_radius = 6378100. (* MongoDB's, in metres *)
let tiny = 1e-15
let dot a b = (a.x *. b.x) +. (a.y *. b.y) +. (a.z *. b.z)
let cross a b = { x = (a.y *. b.z) -. (a.z *. b.y); y = (a.z *. b.x) -. (a.x *. b.z); z = (a.x *. b.y) -. (a.y *. b.x) }
let length a = sqrt (dot a a)
let scale a k = { x = a.x *. k; y = a.y *. k; z = a.z *. k }
let angle a b = Float.atan2 (length (cross a b)) (dot a b)
let triple a b c = dot (cross a b) c

let vector (lng, lat) =
  let r = Float.pi /. 180. in
  let lng = lng *. r and lat = lat *. r in
  { x = cos lat *. cos lng; y = cos lat *. sin lng; z = sin lat }

type edge = { a : vector; b : vector; normal : vector }

let edge a b =
  let n = cross a b in
  let l = length n in
  { a; b; normal = (if l = 0. then n else scale n (1. /. l)) }

(* whether the point is over the edge and not beyond its ends *)
let beside e p = dot (cross e.normal e.a) p >= -.tiny && dot (cross e.b e.normal) p >= -.tiny
let on e p = Float.abs (dot e.normal p) <= tiny && beside e p && dot p e.a +. dot p e.b > 0.
let to_edge p e = if beside e p && dot p e.a +. dot p e.b > 0. then Float.abs (asin (dot e.normal p)) else Float.min (angle p e.a) (angle p e.b)

(* in the middle of both *)
let crossing e f =
  let s = triple e.a f.a e.b in
  let same t = if s > 0. then t > tiny else t < -.tiny in
  Float.abs s > tiny && same (triple f.a e.b f.b) && same (triple e.b f.b e.a) && same (triple f.b e.a f.a)

let touching e f = crossing e f || on e f.a || on e f.b || on f e.a || on f e.b

(* a cap around a ring says of most points at once that they are outside *)
type ring = { edges : edge array; middle : vector; reach : float }

let edges points = Array.init (Array.length points - 1) (fun i -> edge points.(i) points.(i + 1))

let ring points =
  let corners = Array.sub points 0 (Array.length points - 1) in
  let sum = Array.fold_left (fun s p -> { x = s.x +. p.x; y = s.y +. p.y; z = s.z +. p.z }) { x = 0.; y = 0.; z = 0. } corners in
  let middle = scale sum (1. /. Float.max tiny (length sum)) in
  { edges = edges points; middle; reach = Array.fold_left (fun r p -> Float.min r (dot middle p)) 1. corners }

let on_ring r p = Array.exists (fun e -> on e p) r.edges

(* how often the ring goes around the point *)
let around r p =
  let c = dot r.middle p in
  c >= r.reach -. 1e-12 && c > 0.
  &&
  let turn e = Float.atan2 (triple e.a e.b p) (dot e.a e.b -. (dot e.a p *. dot e.b p)) in
  Float.abs (Array.fold_left (fun sum e -> sum +. turn e) 0. r.edges) > Float.pi

type shape = Point of vector | Line of edge array | Polygon of ring * ring list

let covers outer holes p = on_ring outer p || (around outer p && List.for_all (fun h -> on_ring h p || not (around h p)) holes)
let edges_of = function Point _ -> [||] | Line l -> l | Polygon (outer, holes) -> Array.concat (outer.edges :: List.map (fun h -> h.edges) holes)
let corners = function Point p -> [| p |] | s -> Array.concat [ Array.map (fun e -> e.a) (edges_of s); Array.map (fun e -> e.b) (edges_of s) ]
let some_edges test a b = let b = edges_of b in Array.exists (fun e -> Array.exists (test e) b) (edges_of a)

let rec meet a b =
  match (a, b) with
  | Point p, Point q -> angle p q <= tiny
  | Point p, Line l | Line l, Point p -> Array.exists (fun e -> on e p) l
  | Point p, Polygon (o, h) | Polygon (o, h), Point p -> covers o h p
  | Line _, Line _ -> some_edges touching a b
  | Line l, Polygon (o, h) -> covers o h l.(0).a || some_edges touching a b
  | Polygon _, Line _ -> meet b a
  | Polygon (o, h), Polygon (o', h') -> covers o h o'.edges.(0).a || covers o' h' o.edges.(0).a || some_edges touching a b

let contains area shape =
  match area with
  | Point _ | Line _ -> false
  | Polygon (o, holes) -> (
    Array.for_all (covers o holes) (corners shape)
    && (not (some_edges crossing area shape))
    &&
    match shape with
    | Polygon (o', h') -> not (List.exists (fun h -> covers o' h' h.middle && not (on_ring o' h.middle)) holes)
    | _ -> true)

let to_shape p = function
  | Point q -> angle p q
  | Polygon (o, h) when covers o h p -> 0.
  | s -> Array.fold_left (fun d e -> Float.min d (to_edge p e)) Float.infinity (edges_of s)

(* ---- GeoJSON ------------------------------------------------------------------------------ *)

exception Malformed

let position v =
  match as_point v with
  | Some (lng, lat) when Float.abs lng <= 180. && Float.abs lat <= 90. -> vector (lng, lat)
  | _ -> raise Malformed

let each f = function Bson.Array l -> List.map f l | _ -> raise Malformed
let path ~least v = match Array.of_list (each position v) with l when Array.length l >= least -> l | _ -> raise Malformed

let closed v =
  let l = path ~least:4 v in
  if l.(0) <> l.(Array.length l - 1) then raise Malformed;
  ring l

let line v = Line (edges (path ~least:2 v))
let polygon v = match each closed v with outer :: holes -> Polygon (outer, holes) | [] -> raise Malformed

let rec geometry (v : Bson.t) =
  let coordinates () = match Bson.get v "coordinates" with Some c -> c | None -> raise Malformed in
  match Bson.get v "type" with
  | Some (String "Point") -> [ Point (position (coordinates ())) ]
  | Some (String "LineString") -> [ line (coordinates ()) ]
  | Some (String "Polygon") -> [ polygon (coordinates ()) ]
  | Some (String "MultiPoint") -> each (fun p -> Point (position p)) (coordinates ())
  | Some (String "MultiLineString") -> each line (coordinates ())
  | Some (String "MultiPolygon") -> each polygon (coordinates ())
  | Some (String "GeometryCollection") -> List.concat (each geometry (Option.value ~default:Bson.Null (Bson.get v "geometries")))
  | Some _ -> raise Malformed
  | None -> [ Point (position v) ]

let asked name v = match geometry v with [] | (exception Malformed) -> Refused.refuse 2 "%s: malformed geometry: %s" name (Bson.to_string v) | g -> g
let stored v = match geometry v with g -> g | exception Malformed -> []

(* ---- the operators ---------------------------------------------------------------------------- *)

let places (v : Bson.t) = match v with Array ((Array _ | Document _) :: _ as l) -> l | v -> [ v ]

(* on the plane, edges included *)
let in_ring ring (x, y) =
  let n = Array.length ring in
  let inside = ref false and edge = ref false in
  for i = 0 to n - 1 do
    let ax, ay = ring.(i) and bx, by = ring.((i + 1) mod n) in
    let turn = ((bx -. ax) *. (y -. ay)) -. ((by -. ay) *. (x -. ax)) in
    if turn = 0. && x >= Float.min ax bx && x <= Float.max ax bx && y >= Float.min ay by && y <= Float.max ay by then edge := true;
    if ay > y <> (by > y) && x < ((bx -. ax) *. (y -. ay) /. (by -. ay)) +. ax then inside := not !inside
  done;
  !inside || !edge

let within (operand : Bson.t) =
  let bad () = Refused.refuse 2 "unknown geo specifier: %s" (Bson.to_string operand) in
  let point v = match as_point v with Some p -> p | None -> bad () in
  let radius v = match number v with Some r when r >= 0. -> r | _ -> bad () in
  let points test v = List.exists (fun v -> match as_point v with Some p -> test p | None -> false) (places v) in
  match operand with
  | Document (("$geometry", g) :: _) ->
    let area = asked "$geoWithin" g in
    if List.exists (function Polygon _ -> false | _ -> true) area then Refused.refuse 2 "$geoWithin needs a Polygon or a MultiPolygon";
    fun v ->
      List.exists (fun v -> match stored v with [] -> false | g -> List.for_all (fun s -> List.exists (fun a -> contains a s) area) g) (places v)
  | Document [ ("$box", Array [ a; b ]) ] ->
    let x1, y1 = point a and x2, y2 = point b in
    points (fun (x, y) -> x >= Float.min x1 x2 && x <= Float.max x1 x2 && y >= Float.min y1 y2 && y <= Float.max y1 y2)
  | Document [ ("$center", Array [ c; r ]) ] ->
    let c = point c and r = radius r in
    points (fun p -> plane p c <= r)
  | Document [ ("$centerSphere", Array [ c; r ]) ] ->
    let c = vector (point c) and r = radius r in
    fun v ->
      List.exists
        (fun v -> match stored v with [] -> false | g -> List.for_all (fun s -> Array.for_all (fun p -> angle p c <= r) (corners s)) g)
        (places v)
  | Document [ ("$polygon", Array (_ :: _ :: _ :: _ as l)) ] -> points (in_ring (Array.of_list (List.map point l)))
  | _ -> bad ()

let intersects (operand : Bson.t) =
  match operand with
  | Document (("$geometry", g) :: _) ->
    let g = asked "$geoIntersects" g in
    fun v -> List.exists (fun v -> List.exists (fun s -> List.exists (meet s) g) (stored v)) (places v)
  | _ -> Refused.refuse 2 "$geoIntersects needs a $geometry"

type centre = { measure : Bson.t -> float; min : float; max : float }

let centre ~all (name, (v : Bson.t)) =
  let geometry, options =
    match v with
    | Document d when List.mem_assoc "$geometry" d -> (List.assoc_opt "$geometry" d, d)
    | Document d when List.mem_assoc "coordinates" d -> (Some v, all)
    | _ -> (None, all)
  in
  let point =
    match as_point (Option.value ~default:v geometry) with
    | Some p -> p
    | None -> Refused.refuse 2 "%s requires a point, given %s" name (Bson.to_string v)
  in
  let on_sphere unit_ =
    if Float.abs (fst point) > 180. || Float.abs (snd point) > 90. then Refused.refuse 2 "%s: the point is out of bounds: %s" name (Bson.to_string v);
    let c = vector point in
    fun v -> unit_ *. List.fold_left (fun d s -> Float.min d (to_shape c s)) Float.infinity (stored v)
  in
  let measure =
    match (geometry, name) with
    | Some _, _ -> on_sphere earth_radius
    | None, "$nearSphere" -> on_sphere 1.
    | None, _ -> fun v -> ( match as_point v with Some p -> plane p point | None -> Float.infinity)
  in
  let bound key default =
    match List.assoc_opt key options with
    | None -> default
    | Some v -> ( match number v with Some d when d >= 0. -> d | _ -> Refused.refuse 2 "%s must be non-negative" key)
  in
  { measure; min = bound "$minDistance" 0.; max = bound "$maxDistance" Float.max_float }

let nearest c v =
  let nearer ((least, _) as best) place = let d = c.measure place in if d < least then (d, place) else best in
  List.fold_left nearer (Float.infinity, Bson.Null) (places v)

let distance c v = fst (nearest c v)
let is_in_range c d = d >= c.min && d <= c.max
let near c v = is_in_range c (distance c v)
