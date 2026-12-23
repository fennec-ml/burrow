type t = { side : int; i : float; j : float }

(* so many of them are on half of an edge of the cube *)
let half = 536870912.

(* the sides as S2 has them: where a point is seen on one, and back *)
let onto side (p : Globe.t) =
  match side with
  | 0 -> (p.y /. p.x, p.z /. p.x)
  | 1 -> (-.p.x /. p.y, p.z /. p.y)
  | 2 -> (-.p.x /. p.z, -.p.y /. p.z)
  | 3 -> (p.z /. p.x, p.y /. p.x)
  | 4 -> (p.z /. p.y, -.p.x /. p.y)
  | _ -> (-.p.y /. p.z, -.p.x /. p.z)

let from side u v : Globe.t =
  match side with
  | 0 -> { x = 1.; y = u; z = v }
  | 1 -> { x = -.u; y = 1.; z = v }
  | 2 -> { x = -.u; y = -.v; z = 1. }
  | 3 -> { x = -1.; y = -.v; z = -.u }
  | 4 -> { x = v; y = -1.; z = -.u }
  | _ -> { x = v; y = u; z = -1. }

let side (p : Globe.t) =
  let x = Float.abs p.x and y = Float.abs p.y and z = Float.abs p.z in
  let axis, along = if x > y && x > z then (0, p.x) else if x <= y && y > z then (1, p.y) else (2, p.z) in
  if along < 0. then axis + 3 else axis

(* On the cube they are wider in the middle of a row than at its ends, so that on the earth all are nearly as wide. *)
let number u =
  let root = let u = 3. *. Float.abs u in sqrt (1. +. u) in
  Float.min ((2. *. half) -. 1.) (Float.floor (half *. if u >= 0. then root else 2. -. root))

let start i =
  let s = (i /. half) -. 1. in
  let up = let up = 1. +. Float.abs s in up *. up in
  if s >= 0. then (up -. 1.) /. 3. else (1. -. up) /. 3.

let of_point p =
  let side = side p in
  let u, v = onto side p in
  { side; i = number u; j = number v }

let corners { side; i; j } =
  let corner i j = Globe.unit (from side (start i) (start j)) in
  [| corner i j; corner (i +. 1.) j; corner (i +. 1.) (j +. 1.); corner i (j +. 1.) |]

let border t = let l = corners t in Array.append l [| l.(0) |]

let has { side = i'; i; j } p =
  let u, v = onto i' p in
  side p = i' && u >= start i && u <= start (i +. 1.) && v >= start j && v <= start (j +. 1.)
