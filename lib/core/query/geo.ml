type t = { area : Area.t; holds : Bson.t -> bool }

let refuse format = Refused.refuse 2 format
let or_refuse f v = match f v with p -> p | exception Geojson.No_place why -> refuse "%s" why

(* ---- the places in a value: itself, and the elements of an array ----------------------------------------- *)

let places (v : Bson.t) =
  let read v = match Geojson.read v with place -> Some (v, place) | exception Geojson.No_place _ -> None in
  match v with
  | Document _ -> Option.to_list (read v)
  | Array l -> List.filter_map read (v :: List.filter (function Bson.Document _ | Array _ -> true | _ -> false) l)
  | _ -> []

let any area ~figures = { area; holds = (fun v -> List.exists (function _, Geojson.At (x, y) -> Area.holds area x y | _, Figures l -> figures l) (places v)) }

(* ---- $geoWithin and $geoIntersects --------------------------------------------------------------------------- *)

let only name (operand : Bson.t) =
  match operand with
  | Document [ field ] -> field
  | Document [] -> refuse "geo query doesn't have any geometry"
  | Document _ -> refuse "%s doesn't accept multiple shapes %s" name (Bson.to_string operand)
  | _ -> refuse "geometry must be an object"

let members : Bson.t -> Bson.t list = function Array l -> l | Document d -> List.map snd d | v -> refuse "unknown geo specifier: %s" (Bson.to_string v)
let point = or_refuse Geojson.pair

let circle shape =
  match members shape with
  | centre :: (([] | [ _ ]) as rest) -> (
    let x, y = point centre and radius = match rest with [ r ] -> r | _ -> Null in
    match Bson.as_float radius with Some r when r >= 0. -> (x, y, r) | _ -> refuse "Radius must be a non-negative number: %s" (Bson.to_string radius))
  | _ -> refuse "Only 2 fields allowed for circular region, but more were provided"

let figures_of : Geojson.t -> Area.figure list = function At (x, y) -> [ Area.figure (Point (Sphere.point x y)) ] | Figures l -> l

let within operand =
  let none _ = false in
  match only "$geoWithin" operand with
  | "$box", shape -> (
    match List.map point (List.filteri (fun i _ -> i < 2) (members shape)) with
    | [ (x, y); (x', y') ] -> any (Box [| Float.min x x'; Float.min y y'; Float.max x x'; Float.max y y' |]) ~figures:none
    | _ -> refuse "a $box needs two corners")
  | "$center", shape -> let x, y, r = circle shape in any (Disc [| x; y; 0.; r |]) ~figures:none
  | "$polygon", shape ->
    let corners = Array.of_list (List.map point (members shape)) in
    if Array.length corners < 3 then refuse "Polygon must have at least 3 points, instead got %d vertices" (Array.length corners);
    any (Area.flat corners) ~figures:none
  | "$centerSphere", shape ->
    let x, y, r = circle shape in
    if not (Sphere.is_on x y) then refuse "Longitude/latitude is out of bounds, lng: %g lat: %g" x y;
    let centre = Sphere.point x y and r = r +. Area.near in
    (* A shape is in the circle if it has nothing in the one around the other end of the earth. *)
    let is_in (f : Area.figure) = r >= Float.pi || Shape.distance (Sphere.times (-1.) centre) f.shape >= Float.pi -. r in
    any (Area.cap centre ~least:0. ~most:(Sphere.chord_of r)) ~figures:(List.for_all is_in)
  | "$geometry", shape ->
    let parts = figures_of (or_refuse (Geojson.read ~big:true) shape) in
    if List.exists (fun (f : Area.figure) -> match f.shape with Polygon _ -> false | _ -> true) parts then
      refuse "$within not supported with provided geometry: %s" (Bson.to_string operand);
    any (Area.round parts) ~figures:(List.for_all (fun f -> List.exists (fun part -> Overlap.within part f) parts))
  | name, v -> refuse "unknown geo specifier: %s: %s" name (Bson.to_string v)

let intersects operand =
  match only "$geoIntersects" operand with
  | "$geometry", shape ->
    let parts = figures_of (or_refuse (Geojson.read ~big:true) shape) in
    any (Area.round parts) ~figures:(List.exists (fun f -> List.exists (fun part -> Overlap.meet part f) parts))
  | "$centerSphere", _ -> any (Round []) ~figures:(fun _ -> false)
  | ("$box" | "$center" | "$polygon"), _ -> refuse "$geoIntersect not supported with provided geometry: %s" (Bson.to_string operand)
  | name, v -> refuse "unknown geo specifier: %s: %s" name (Bson.to_string v)

(* ---- $near and $nearSphere --------------------------------------------------------------------------------------- *)

type centre = { around : Area.t; radian : float; is_geojson : bool; min : float; max : float }

let centre ~all (name, (operand : Bson.t)) =
  let bound options key default =
    match Option.map (fun v -> (v, Bson.as_float v)) (List.assoc_opt key options) with
    | None -> default
    | Some (_, Some d) when d >= 0. -> d
    | Some (v, _) -> refuse "%s must be a non-negative number, not %s" key (Bson.to_string v)
  in
  let geometry, options =
    match operand with
    | Document (("$geometry", g) :: options) ->
      let known = [ "$minDistance"; "$maxDistance" ] in
      (match List.find_opt (fun (option, _) -> not (List.mem option known)) options with Some (o, _) -> refuse "invalid argument in geo near query: %s" o | None -> ());
      if List.exists (fun (o, _) -> List.mem o known) all then refuse "%s takes its distances beside $geometry" name;
      (Some g, options)
    | Document _ when Bson.get operand "coordinates" <> None -> (Some operand, all)
    | _ -> (None, all)
  in
  match geometry with
  | Some g -> (
    match (or_refuse Geojson.read g, g) with
    | At (x, y), Document _ when Bson.get g "coordinates" <> None ->
      let min = bound options "$minDistance" 0. and max = bound options "$maxDistance" Float.max_float in
      let chord d = Sphere.chord_of (d /. Sphere.earth) in
      { around = Area.cap (Sphere.point x y) ~least:(chord min) ~most:(chord max); radian = Sphere.earth; is_geojson = true; min; max }
    | _ -> refuse "invalid point in geo near query $geometry argument: %s" (Bson.to_string g))
  | None ->
    let x, y = point operand in
    let third = match operand with Array (_ :: _ :: v :: _) -> [ ("$maxDistance", v) ] | _ -> [] in
    let min = bound options "$minDistance" 0. and max = bound (options @ third) "$maxDistance" Float.max_float in
    if name <> "$nearSphere" then { around = Disc [| x; y; min; max |]; radian = 1.; is_geojson = false; min; max }
    else if not (Sphere.is_on x y) then refuse "%s: the point is out of bounds: %s" name (Bson.to_string operand)
    else { around = Area.cap (Sphere.point x y) ~least:(Sphere.chord_of min) ~most:(Sphere.chord_of max); radian = 1.; is_geojson = false; min; max }

let measure c (place : Geojson.t) =
  match (c.around, place) with
  | Cap a, At (x, y) when Sphere.is_on x y -> c.radian *. Sphere.angle { x = a.(0); y = a.(1); z = a.(2) } (Sphere.point x y)
  | Cap a, Figures l ->
    let from = Sphere.{ x = a.(0); y = a.(1); z = a.(2) } in
    c.radian *. List.fold_left (fun d (f : Area.figure) -> Float.min d (Shape.distance from f.shape)) Float.infinity l
  | Disc a, At (x, y) -> Area.far x y a.(0) a.(1)
  | _ -> Float.infinity

let nearest c v =
  let nearer ((least, _) as best) (v, place) = let d = measure c place in if d < least then (d, v) else best in
  List.fold_left nearer (Float.infinity, Bson.Null) (places v)

let distance c v = fst (nearest c v)
let is_in_range c d = d >= c.min && d <= c.max
let near c = { area = c.around; holds = (fun v -> is_in_range c (distance c v)) }
