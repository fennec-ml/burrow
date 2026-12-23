type t = { x : float; y : float; z : float }

let earth = 6378100. (* MongoDB's, in metres *)
let same (a : t) (b : t) = a.x = b.x && a.y = b.y && a.z = b.z
let dot a b = (a.x *. b.x) +. (a.y *. b.y) +. (a.z *. b.z)
let cross a b = { x = (a.y *. b.z) -. (a.z *. b.y); y = (a.z *. b.x) -. (a.x *. b.z); z = (a.x *. b.y) -. (a.y *. b.x) }
let plus a b = { x = a.x +. b.x; y = a.y +. b.y; z = a.z +. b.z }
let minus a b = { x = a.x -. b.x; y = a.y -. b.y; z = a.z -. b.z }
let times k a = { x = k *. a.x; y = k *. a.y; z = k *. a.z }
let length a = sqrt (dot a a)
let unit a = let l = length a in if l > 0. then times (1. /. l) a else a
let is_on lng lat = Float.abs lng <= 180. && Float.abs lat <= 90.

let point lng lat =
  let degree = Float.pi /. 180. in
  let lng = lng *. degree and lat = lat *. degree in
  let c = cos lat in
  { x = c *. cos lng; y = c *. sin lng; z = sin lat }

(* ---- distances: the arc over a chord, or over that to the other end of the earth, for near its end a sine says little ---- *)

let chord a b = let d = minus a b in dot d d
let angle a b = if dot a b >= 0. then 2. *. asin (0.5 *. length (minus a b)) else Float.pi -. (2. *. asin (0.5 *. length (plus a b)))
let chord_of angle = if angle >= Float.pi then 4. else let s = 2. *. sin (0.5 *. angle) in s *. s

(* What [a] and [b] have in common is taken away before anything is multiplied, so that short arcs are as exact as long ones. *)
let across a b = cross a (minus b a)

let to_arc p a b =
  let n = across a b in
  if n.x = 0. && n.y = 0. && n.z = 0. then angle p a
  else
    let n = unit n in
    if dot (cross n a) p >= 0. && dot (cross b n) p >= 0. && dot p (plus a b) > 0. then asin (Float.min 1. (Float.abs (dot n (minus p a))))
    else Float.min (angle p a) (angle p b)
