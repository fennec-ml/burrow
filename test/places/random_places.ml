(* Places by chance, and what can be asked about them. Half of them are in a few towns, and many where a sphere or a map of it has its
   edges: at the poles, the date line, and where the faces of a cube around it meet. *)
open Burrow_core
open Bson

let between a b = a +. Random.float (b -. a)
let either x = if Random.bool () then x else -.x
let one_of all = List.nth all (Random.int (List.length all))
let some n f = List.init (1 + Random.int n) (fun _ -> f ())

(* from very small to very large *)
let any_size small large = 10. ** between small large

let on_map (lng, lat) = ((if lng > 180. then lng -. 360. else if lng < -180. then lng +. 360. else lng), Float.max (-90.) (Float.min 90. lat))
let anywhere () = (between (-180.) 180., asin (between (-1.) 1.) *. 180. /. Float.pi)
let beside (lng, lat) far = on_map (lng +. between (-.far) far, lat +. between (-.far) far)
let corner () = 45. +. (90. *. float_of_int (Random.int 4))

let somewhere towns =
  match Random.int 10 with
  | 0 -> anywhere ()
  | 1 -> on_map (between (-180.) 180., either (90. -. any_size (-6.) 1.3))
  | 2 -> on_map (180. +. either (any_size (-6.) 1.), between (-80.) 80.)
  | 3 -> beside (corner (), between (-35.) 35.) 1e-3
  | 4 -> beside (corner (), either 35.264389682754654) 0.01
  | _ -> beside (one_of towns) (any_size (-4.) 0.3)

let towns n = List.init n (fun _ -> anywhere ())

(* ---- values ---------------------------------------------------------------------------------------------- *)

let pair (x, y) = array [ float x; float y ]
let geojson kind coordinates = doc [ ("type", str kind); ("coordinates", coordinates) ]
let point at = geojson "Point" (pair at)

(* so many degrees away from there, in this direction *)
let away (lng, lat) direction far =
  let from = Query.Globe.point lng lat and far = far *. Float.pi /. 180. in
  let east = Query.Globe.(unit (cross { x = 0.; y = 0.; z = 1. } from)) in
  let north = Query.Globe.cross from east in
  let v = Query.Globe.(plus (times (cos far) from) (times (sin far) (plus (times (cos direction) east) (times (sin direction) north)))) in
  let degrees angle = angle *. 180. /. Float.pi in
  on_map (degrees (atan2 v.y v.x), degrees (atan2 v.z (sqrt ((v.x *. v.x) +. (v.y *. v.y)))))

(* corners around a middle in the order of their directions, so that no edge crosses another, and the first of them again *)
let ring ?(least = 0.4) at far n =
  let corner i = away at (2. *. Float.pi *. (float_of_int i +. between 0. 0.8) /. float_of_int n) (far *. between least 1.) in
  let corners = List.init n corner in
  array (List.map pair (corners @ [ List.hd corners ]))

let polygon at far =
  let n = 5 + Random.int 30 in
  array (ring at far n :: (if Random.int 4 = 0 then [ ring ~least:0.1 at (0.1 *. far) 5 ] else []))

let line at far = array (List.init (2 + Random.int 4) (fun _ -> pair (beside at far)))

let around at far f = array (some 3 (fun () -> f (beside at far)))

let with_inside at far =
  if Random.bool () then geojson "Polygon" (polygon at far) else geojson "MultiPolygon" (around at far (fun at -> polygon at (0.5 *. far)))

let single at far =
  match Random.int 6 with
  | 2 -> geojson "LineString" (line at far)
  | 3 -> geojson "MultiPoint" (around at far pair)
  | 4 -> geojson "MultiLineString" (around at far (fun at -> line at far))
  | _ -> with_inside at far

(* a collection has no other in it *)
let shape at far =
  if Random.int 7 > 0 then single at far
  else doc [ ("type", str "GeometryCollection"); ("geometries", around at far (fun at -> if Random.bool () then point at else single at (0.5 *. far))) ]

let place ?(points = false) at =
  match Random.int 8 with 0 | 1 | 2 -> pair at | 3 | 4 | 5 -> point at | _ -> if points then point at else shape at (any_size (-4.) 1.)

(* ---- questions -------------------------------------------------------------------------------------------- *)

let of_ operator name v = doc [ (operator, doc [ (name, v) ]) ]

(* so many degrees large, or from very small to very large *)
let radius = function Some far -> far *. Float.pi /. 180. | None -> any_size (-7.) 0.5

let on_earth ?far at =
  let circle = radius far and far = Option.value far ~default:(any_size (-3.) 1.5) in
  match Random.int 5 with
  | 0 | 1 -> of_ "$geoWithin" "$centerSphere" (array [ pair at; float circle ])
  | 2 | 3 -> of_ "$geoWithin" "$geometry" (with_inside at far)
  | _ -> of_ "$geoIntersects" "$geometry" (shape at far)

let on_map_only ?far at =
  let circle = radius far and far = Option.value far ~default:(any_size (-3.) 1.5) in
  let x, y = at in
  match Random.int 4 with
  | 0 -> of_ "$geoWithin" "$box" (array [ pair at; pair (x +. far, y +. far) ])
  | 1 -> of_ "$geoWithin" "$center" (array [ pair at; float far ])
  | 2 -> of_ "$geoWithin" "$polygon" (array (List.init (3 + Random.int 6) (fun _ -> pair (x +. between (-.far) far, y +. between (-.far) far))))
  | _ -> of_ "$geoWithin" "$centerSphere" (array [ pair at; float circle ])

(* no farther and no nearer than that, with the whole of what is measured *)
let limits whole =
  let far = whole *. any_size (-6.) 0. in
  match Random.int 4 with 0 | 1 -> [] | 2 -> [ ("$maxDistance", float far) ] | _ -> [ ("$minDistance", float (Random.float far)); ("$maxDistance", float far) ]

let near at = doc [ ("$near", doc (("$geometry", point at) :: limits 2e7)) ]
let near_on_sphere at = doc (("$nearSphere", pair at) :: limits 3.2)
let near_on_map at = doc (("$near", pair at) :: limits 180.)
