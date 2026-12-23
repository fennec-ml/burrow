type t = { area : Area.t; holds : Bson.t -> bool; point : (float * float) option; vouched : bool }

let refuse format = Refused.refuse 2 format
let or_refuse f v = match f v with p -> p | exception Geojson.No_place why -> refuse "%s" why
let unknown name v = refuse "unknown geo specifier: %s: %s" name (Bson.to_string v)
let unsupported name operand = refuse "%s not supported with provided geometry: %s" name (Bson.to_string operand)

(* ---- the places in a value: itself, and the elements of an array ----------------------------------------- *)

let places (v : Bson.t) =
  let read v = match Geojson.read v with place -> Some (v, place) | exception Geojson.No_place _ -> None in
  match v with
  | Document _ -> Option.to_list (read v)
  | Array l -> List.filter_map read (v :: List.filter (function Bson.Document _ | Array _ -> true | _ -> false) l)
  | _ -> []

let any ?point area ~figures =
  let holds v = List.exists (function _, Geojson.At (x, y) -> Area.holds area x y | _, Figures l -> figures l) (places v) in
  { area; holds; point; vouched = false }

(* ---- $geoWithin and $geoIntersects --------------------------------------------------------------------------- *)

let only name (operand : Bson.t) =
  match operand with
  | Document [ field ] -> field
  | Document [] -> refuse "geo query doesn't have any geometry"
  | Document _ -> refuse "%s doesn't accept multiple shapes %s" name (Bson.to_string operand)
  | _ -> refuse "geometry must be an object"

let members name : Bson.t -> Bson.t list = function Array l -> l | Document d -> List.map snd d | v -> unknown name v
let point = or_refuse Geojson.pair

let circle name shape =
  match members name shape with
  | centre :: (([] | [ _ ]) as rest) -> (
    let x, y = point centre and radius = match rest with [ r ] -> r | _ -> Null in
    match Bson.as_float radius with Some r when r >= 0. -> (x, y, r) | _ -> refuse "Radius must be a non-negative number: %s" (Bson.to_string radius))
  | _ -> refuse "Only 2 fields allowed for circular region, but more were provided"

let figures_of : Geojson.t -> Area.figure list = function At (x, y) -> [ Area.figure (Point (Globe.point x y)) ] | Figures l -> l

let within operand =
  let none _ = false in
  match only "$geoWithin" operand with
  | "$box", shape -> (
    match List.map point (List.filteri (fun i _ -> i < 2) (members "$box" shape)) with
    | [ (x, y); (x', y') ] -> any (Box [| Float.min x x'; Float.min y y'; Float.max x x'; Float.max y y' |]) ~figures:none
    | _ -> refuse "a $box needs two corners")
  | "$center", shape -> let x, y, r = circle "$center" shape in any (Disc [| x; y; 0.; r |]) ~figures:none
  | "$polygon", shape ->
    let corners = Array.of_list (List.map point (members "$polygon" shape)) in
    if Array.length corners < 3 then refuse "Polygon must have at least 3 points, instead got %d vertices" (Array.length corners);
    any (Area.flat corners) ~figures:none
  | "$centerSphere", shape ->
    let x, y, r = circle "$centerSphere" shape in
    if not (Globe.is_on x y) then refuse "Longitude/latitude is out of bounds, lng: %g lat: %g" x y;
    let centre = Globe.point x y and r = r +. Area.near in
    (* A shape is in the circle if it has nothing in the one around the other end of the earth. *)
    let is_in (f : Area.figure) = r >= Float.pi || Shape.distance (Globe.times (-1.) centre) f.shape >= Float.pi -. r in
    any (Area.cap centre ~least:0. ~most:(Globe.chord_of r)) ~figures:(List.for_all is_in)
  | "$geometry", shape ->
    (* the lines and points of a collection do not count *)
    let is_polygon (f : Area.figure) = match f.shape with Polygon _ -> true | Line _ | Point _ -> false in
    let parts = List.filter is_polygon (figures_of (or_refuse (Geojson.read ~big:true) shape)) in
    if parts = [] then unsupported "$within" operand;
    any (Area.round parts) ~figures:(List.for_all (fun f -> List.exists (fun part -> Overlap.within part f) parts))
  | name, v -> unknown name v

let intersects operand =
  match only "$geoIntersects" operand with
  | "$geometry", shape ->
    let asked = or_refuse (Geojson.read ~big:true) shape in
    let parts = figures_of asked and point = match asked with At (x, y) -> Some (x, y) | Figures _ -> None in
    any ?point (Area.round parts) ~figures:(List.exists (fun f -> List.exists (fun part -> Overlap.meet part f) parts))
  | "$centerSphere", _ -> any (Round []) ~figures:(fun _ -> false)
  | ("$box" | "$center" | "$polygon"), _ -> unsupported "$geoIntersect" operand
  | name, v -> unknown name v

(* ---- $near and $nearSphere --------------------------------------------------------------------------------------- *)

type centre = { around : Area.t; radian : float; is_geojson : bool; min : float; max : float; at : float * float }

let centre ~all (name, (operand : Bson.t)) =
  let limits ?(within = false) options =
    let limit key (no_number, negative) default =
      match Option.map (fun v -> (Bson.as_float v, v)) (List.assoc_opt key options) with
      | None -> default
      | Some (Some d, _) when d >= 0. && not (within && d = Float.infinity) -> d
      | Some (d, v) -> Refused.refuse (if within then 2 else if d = None then no_number else negative) "%s must be a non-negative number, not %s" key (Bson.to_string v)
    in
    (limit "$minDistance" (16893, 16894) 0., limit "$maxDistance" (16895, 16896) Float.infinity)
  in
  let on_earth (x, y) ~radian ~is_geojson (min, max) =
    let chord d = Globe.chord_of (d /. radian) in
    { around = Area.cap (Globe.point x y) ~least:(chord min) ~most:(chord max); radian; is_geojson; min; max; at = (x, y) }
  in
  match operand with
  | Document options when List.mem_assoc "$geometry" options ->
    let known name = List.mem name [ "$geometry"; "$minDistance"; "$maxDistance" ] in
    Option.iter (fun (o, _) -> refuse "invalid argument in geo near query: %s" o) (List.find_opt (fun (o, _) -> not (known o)) options);
    if all <> [] then refuse "geo near accepts just one argument: the distances stand beside $geometry";
    let shape = List.assoc "$geometry" options in
    on_earth (or_refuse Geojson.point shape) ~radian:Globe.earth ~is_geojson:true (limits ~within:true options)
  | Document ((_, first) :: _) when Bson.get operand "coordinates" <> None && not (Num.is_number first) -> on_earth (or_refuse Geojson.point operand) ~radian:Globe.earth ~is_geojson:true (limits all)
  | _ ->
    let x, y = point operand in
    let third =
      match members name operand with
      | [ _; _ ] -> []
      | [ _; _; v ] when Num.is_number v -> if Bson.compare v (Int 0) < 0 then Refused.refuse 18522 "max distance must be non-negative" else [ ("$maxDistance", v) ]
      | _ -> refuse "invalid point provided to geo near query: %s" (Bson.to_string operand)
    in
    let (min, max) as limits = limits (all @ third) in
    if name <> "$nearSphere" then { around = Disc [| x; y; min; max |]; radian = 1.; is_geojson = false; min; max; at = (x, y) }
    else if Globe.is_on x y then on_earth (x, y) ~radian:1. ~is_geojson:false limits
    else refuse "Legacy point is out of bounds for spherical query"

let is_measured_on (frame : Cell.frame) c =
  let is_flat = match c.around with Cap _ -> false | _ -> true and x, y = c.at and until = frame.from +. frame.width in
  if not frame.on_plane then not is_flat
  else if c.is_geojson then false
  else if Float.min x y < frame.from || Float.max x y > until then Refused.refuse 16433 "point not in interval of [ %g, %g ]" frame.from until
  else true

let measure c (place : Geojson.t) =
  match (c.around, place) with
  | Cap a, At (x, y) when Globe.is_on x y -> c.radian *. Globe.angle { x = a.(0); y = a.(1); z = a.(2) } (Globe.point x y)
  | Cap a, Figures l ->
    let from = Globe.{ x = a.(0); y = a.(1); z = a.(2) } in
    c.radian *. List.fold_left (fun d (f : Area.figure) -> Float.min d (Shape.distance from f.shape)) Float.infinity l
  | Disc a, At (x, y) -> Area.far x y a.(0) a.(1)
  | _ -> Float.infinity

let nearest c path doc =
  let best = ref (Float.infinity, Bson.Null) in
  let see (v, place) = let d = measure c place in if d < fst !best then best := (d, v) in
  ignore (Path.exists path ~open_last:false ~missing:false (fun v -> List.iter see (places v); false) doc);
  !best

let is_in_range c d =
  let little = 1e-14 *. Float.max c.radian d in
  d +. little >= c.min && d -. little <= c.max && d < Float.infinity
