let sign x = if x > 0. then 1 else if x < 0. then -1 else 0

(* in which direction one goes around the middle of a plane, from [a] by [b] and [c] back to [a] *)
let winding a b c =
  let products = Globe.products in
  let go (x, y) (x', y') =
    let k = if products x x' y y' > 0. then -1. else 1. in
    let dx = x +. (k *. x') and dy = y +. (k *. y') in
    let here = products x x y y and there = products x' x' y' y' in
    if here < there || (here = there && (x < x' || (x = x' && y < y'))) then sign (products x dy (-.y) dx *. k) else sign (products dx y' (-.dy) x')
  in
  Int.compare (go a b + go b c + go c a) 0

let is_first (p : Globe.t) (q : Globe.t) = p.x < q.x || (p.x = q.x && (p.y < q.y || (p.y = q.y && p.z < q.z)))

(* Three points almost on one great circle. The differences between them are exact, and those of the two shortest ways are
   multiplied. What is still zero is decided as if the points were moved by next to nothing, along x less than along y, and along
   y less than along z. *)
let close (a : Globe.t) (b : Globe.t) (c : Globe.t) =
  let open Globe in
  let toward p q = if dot p q > 0. then -1. else 1. in
  let ab = toward a b and bc = toward b c and ca = toward c a in
  let vab = plus a (times ab b) and vbc = plus b (times bc c) and vca = plus c (times ca a) in
  let dab = dot vab vab and dbc = dot vbc vbc and dca = dot vca vca in
  let from_c () = dot (cross vca vbc) c *. ca in
  let volume =
    if dca < dbc || (dca = dbc && is_first a b) then if dab < dbc || (dab = dbc && is_first a c) then dot (cross vab vca) a *. ab else from_c ()
    else if dab < dca || (dab = dca && is_first b c) then dot (cross vbc vab) b *. bc
    else from_c ()
  in
  if volume <> 0. then sign volume
  else
    let on_plane f = winding (f a) (f b) (f c) in
    match on_plane (fun p -> (p.y, p.z)) with
    | 0 -> ( match on_plane (fun p -> (p.z, p.x)) with 0 -> on_plane (fun p -> (p.x, p.y)) | side -> side)
    | side -> side

(* more than all that rounding can do *)
let clear = 1.6e-15

let of_way (a : Globe.t) (b : Globe.t) (c : Globe.t) =
  let products = Globe.products in
  let x = products a.y b.z (-.a.z) b.y and y = products a.z b.x (-.a.x) b.z and z = products a.x b.y (-.a.y) b.x in
  let along = z *. c.z in
  let volume = products x c.x y c.y +. along in
  if volume > clear then 1 else if volume < -.clear then -1 else if Globe.(same a b || same b c || same c a) then 0 else close a b c

let in_order a b c ~around:o =
  let n = (if of_way b o a >= 0 then 1 else 0) + (if of_way c o b >= 0 then 1 else 0) + if of_way a o c > 0 then 1 else 0 in
  n >= 2

let crossing a b c d =
  let left = of_way a b c and right = of_way a b d in
  if left = 0 || right = 0 then 0 else if left <> right && of_way c d b = left && of_way c d a = right then 1 else -1

(* some direction to begin with around a point, but always the same *)
let north (p : Globe.t) =
  let x = Float.abs p.x and y = Float.abs p.y and z = Float.abs p.z in
  let least = Globe.{ x = 0.012; y = 0.0053; z = 0.00457 } in
  Globe.(unit (cross p (if x > y && x > z then { least with z = 1. } else if x <= y && y > z then { least with x = 1. } else { least with y = 1. })))

let turns_past a b c d =
  let same = Globe.same in
  if same a b || same c d then false
  else if same a d then in_order (north a) c b ~around:a
  else if same b c then in_order (north b) d a ~around:b
  else if same a c then in_order (north a) d b ~around:a
  else same b d && in_order (north b) c a ~around:b

(* also between points that are the same, or at opposite ends of the earth *)
let upright a b = let n = Globe.across a b in if n.x = 0. && n.y = 0. && n.z = 0. then north a else Globe.unit n

let meeting a b c d =
  let open Globe in
  let n = upright a b and m = upright c d in
  let x = upright n m in
  let x = if dot x (plus (plus a b) (plus c d)) < 0. then times (-1.) x else x in
  if in_order a x b ~around:n && in_order c x d ~around:m then x
  else
    (* it is behind an end, for the two lead almost in the same direction: then the nearest end is meant that lies on the other way *)
    let on_way p q ~around = List.filter (fun x -> in_order p x q ~around) in
    let nearer p q = let nearer = Float.compare (chord x p) (chord x q) in if nearer < 0 || (nearer = 0 && is_first p q) then p else q in
    match on_way c d ~around:m [ a; b ] @ on_way a b ~around:n [ c; d ] with [] -> x | p :: rest -> List.fold_left nearer p rest
