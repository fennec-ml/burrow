type piece = {
  face : int;
  around : int;
  counts : int;
  near : float;
  from : float;
  width : float;
  low : float;
  high : float;
  starts : int array;
  edges : float array;
  names : int array;
}

type t = Box of float array | Disc of float array | Flat of piece | Cap of float array | Round of piece list
type figure = { shape : Shape.t; pieces : piece list Lazy.t }

(* About half a centimetre: what is as near as that to a border is on it. MongoDB decides there by the squares of a
   centimetre that it divides the earth into. *)
let near = 1e-9

let lesser (a : float) b = if a < b then a else b
let greater (a : float) b = if a > b then a else b

(* ---- edges, before they are a piece ------------------------------------------------------------------ *)

type lines = { mutable n : int; mutable ends : float array; mutable owners : int array }

let no_lines () = { n = 0; ends = Array.make 32 0.; owners = Array.make 8 0 }

let[@inline] add l name u1 v1 u2 v2 =
  if l.n = Array.length l.owners then begin
    l.ends <- Array.append l.ends l.ends;
    l.owners <- Array.append l.owners l.owners
  end;
  let at = 4 * l.n in
  l.ends.(at) <- u1;
  l.ends.(at + 1) <- v1;
  l.ends.(at + 2) <- u2;
  l.ends.(at + 3) <- v2;
  l.owners.(l.n) <- name;
  l.n <- l.n + 1

let few = 8

(* The edges are put into bands from left to right, about as many as there are edges, so that a point is only held against
   the few of its band. *)
let[@inline] band ~from ~width ~bands u = Int.max 0 (Int.min (bands - 1) (int_of_float ((u -. from) /. width)))

let piece ~face ~around ~counts ~near { n; ends; owners } =
  let from = ref Float.infinity and until = ref Float.neg_infinity and widths = ref 0. in
  let low = ref Float.infinity and high = ref Float.neg_infinity in
  for i = 0 to n - 1 do
    let u1 = ends.(4 * i) and v1 = ends.((4 * i) + 1) and u2 = ends.((4 * i) + 2) and v2 = ends.((4 * i) + 3) in
    let left = lesser u1 u2 and right = greater u1 u2 in
    from := lesser !from left;
    until := greater !until right;
    widths := !widths +. (right -. left);
    if owners.(i) >= 0 then (low := lesser !low (lesser v1 v2); high := greater !high (greater v1 v2))
  done;
  let from = !from -. near and until = !until +. near in
  let bands = if n <= few then 1 else 1 + int_of_float (lesser (float_of_int (2 * n)) (float_of_int n *. (until -. from) /. !widths)) in
  let width = if until > from then (until -. from) /. float_of_int bands else 1. in
  (* between which two each of them is *)
  let firsts = Array.make n 0 and lasts = Array.make n 0 and starts = Array.make (bands + 1) 0 in
  for i = 0 to n - 1 do
    let u1 = ends.(4 * i) and u2 = ends.((4 * i) + 2) in
    let first = band ~from ~width ~bands (lesser u1 u2 -. near) and last = band ~from ~width ~bands (greater u1 u2 +. near) in
    firsts.(i) <- first;
    lasts.(i) <- last;
    for k = first to last do starts.(k + 1) <- starts.(k + 1) + 1 done
  done;
  for k = 1 to bands do starts.(k) <- starts.(k) + starts.(k - 1) done;
  let next = Array.copy starts in
  let edges = Array.make (4 * starts.(bands)) 0. and names = Array.make starts.(bands) 0 in
  for i = 0 to n - 1 do
    for k = firsts.(i) to lasts.(i) do
      let at = next.(k) in
      for j = 0 to 3 do edges.((4 * at) + j) <- ends.((4 * i) + j) done;
      names.(at) <- owners.(i);
      next.(k) <- at + 1
    done
  done;
  { face; around; counts; near; from; width; low = !low; high = !high; starts; edges; names }

(* ---- shapes on the faces ----------------------------------------------------------------------------------- *)

(* a face goes on for some metres behind its border, so that what is near that is seen from both sides *)
let reach = 1.000001

(* below everything that is on a face *)
let below = -2.

(* The part of an edge that is on a face. Where it crosses the lower border, all that is to the right of it has the border of
   the area around it once more, or less: a line below the face from there to the right end tells them. *)
let clip lines face name a b =
  let a = Cube.toward face a and b = Cube.toward face b in
  let from = ref 0. and until = ref 1. in
  (* only where what is [f] in [a] and [g] in [b] is not negative *)
  let keep f g =
    if f < 0. then if g < 0. then until := -1. else from := greater !from (f /. (f -. g)) else if g < 0. then until := lesser !until (f /. (f -. g))
  in
  let open Globe in
  keep ((reach *. a.z) -. a.x) ((reach *. b.z) -. b.x);
  keep ((reach *. a.z) +. a.x) ((reach *. b.z) +. b.x);
  keep ((reach *. a.z) -. a.y) ((reach *. b.z) -. b.y);
  if !from < !until then begin
    let at t = if t = 0. then a else if t = 1. then b else plus a (times t (minus b a)) in
    let height p = (reach *. p.z) +. p.y in
    let low = height (at !from) < 0. and low' = height (at !until) < 0. in
    if low <> low' then begin
      let f = height a and g = height b in
      let t = f /. (f -. g) in
      let p = at t in
      let right = 2. *. reach and u = p.x /. p.z in
      if low then (from := t; add lines (-1) right below u below) else (until := t; add lines (-1) u below right below)
    end;
    let p = at !from and q = at !until in
    (* nothing is in front of the middle of the earth, where the way between opposite points leads through *)
    if (not (low && low')) && p.z > 0. && q.z > 0. then add lines name (p.x /. p.z) (p.y /. p.z) (q.x /. q.z) (q.y /. q.z)
  end

(* well inside, where an edge between two of one face is on no other *)
let is_within (p : Globe.t) = Float.abs p.x < 0.99999 *. p.z && Float.abs p.y < 0.99999 *. p.z

let edges lines name points ~closed =
  let n = Array.length points in
  let seen = Array.map (fun p -> let face = Cube.face p in (face, Cube.toward face p)) points in
  for i = 0 to if closed then n - 1 else n - 2 do
    let j = if i + 1 = n then 0 else i + 1 in
    let f, a = seen.(i) and g, b = seen.(j) in
    if f = g && is_within a && is_within b then add lines.(f) (name + i) (a.x /. a.z) (a.y /. a.z) (b.x /. b.z) (b.y /. b.z)
    else Array.iteri (fun face lines -> clip lines face (name + i) points.(i) points.(j)) lines
  done;
  name + n

(* the corner of a face from which one goes right and up *)
let corners = Array.init Cube.faces (fun face -> Globe.unit (Cube.from face { x = -.reach; y = -.reach; z = 1. }))

(* How many of the polygons have each corner inside. All that is outside of a cap around a polygon is on one side of it, and
   that is most of the corners as a rule. *)
let around polygons =
  let corners_in rings =
    let middle = Globe.unit (List.fold_left (Array.fold_left Globe.plus) Globe.{ x = 0.; y = 0.; z = 0. } rings) in
    let least = List.fold_left (Array.fold_left (fun d p -> lesser d (Globe.dot middle p))) 1. rings in
    let far = lazy (Shape.holds rings (Globe.times (-1.) middle)) in
    let holds corner = if least > 0.01 && Globe.dot middle corner < least -. 0.001 then Lazy.force far else Shape.holds rings corner in
    Array.map (fun corner -> if holds corner then 1 else 0) corners
  in
  List.fold_left (fun sum rings -> Array.map2 ( + ) sum (corners_in rings)) (Array.make Cube.faces 0) polygons

let pieces shapes =
  let polygons = List.filter_map (function Shape.Polygon rings -> Some rings | _ -> None) shapes in
  let filled = Array.init Cube.faces (fun _ -> no_lines ()) and others = Array.init Cube.faces (fun _ -> no_lines ()) in
  let _ : int = List.fold_left (List.fold_left (fun name ring -> edges filled name ring ~closed:true)) 0 polygons in
  let other name = function
    | Shape.Point p -> edges others name [| p; p |] ~closed:false
    | Line l -> edges others name l ~closed:false
    | Polygon _ -> name
  in
  let _ : int = List.fold_left other 0 shapes in
  let on_faces lines around counts =
    let each face = if lines.(face).n = 0 && around.(face) = 0 then None else Some (piece ~face ~around:around.(face) ~counts ~near lines.(face)) in
    List.filter_map each (List.init Cube.faces Fun.id)
  in
  on_faces filled (around polygons) (-1) @ on_faces others (Array.make Cube.faces 0) 0

let figure shape = { shape; pieces = lazy (pieces [ shape ]) }
let round = function [ f ] -> Round (Lazy.force f.pieces) | l -> Round (pieces (List.map (fun f -> f.shape) l))

let flat corners =
  let lines = no_lines () and n = Array.length corners in
  Array.iteri (fun i (x, y) -> let x', y' = corners.(if i + 1 = n then 0 else i + 1) in add lines i x y x' y') corners;
  Flat (piece ~face:Cube.faces ~around:0 ~counts:1 ~near:0. lines)

let cap (c : Globe.t) ~least ~most = Cap [| c.x; c.y; c.z; least; most |]

(* ---- points in them ------------------------------------------------------------------------------------------ *)

type where = Outside | Against | Along | Inside

let bands p = Array.length p.starts - 1
let[@inline] band p u = band ~from:p.from ~width:p.width ~bands:(bands p) u

(* whether an edge comes into the square around a point, so wide to each side; [above] is how far above the edge the point is,
   times the length of that *)
let[@inline] is_near ~near ~above ~right ~up u v u1 v1 u2 v2 =
  Float.abs above <= near *. (Float.abs right +. Float.abs up)
  && u >= lesser u1 u2 -. near && u <= greater u1 u2 +. near && v >= lesser v1 v2 -. near && v <= greater v1 v2 +. near

(* How often the border goes around a point: every edge below it counts, in one direction or the other. An edge that the point
   is on does not. Two more bits say that there is one, and whether [du] and [dv] lead along it or against it. *)
let look p u v ~du ~dv =
  let on = ref 0 and around = ref p.around in
  if u >= p.from && u <= p.from +. (p.width *. float_of_int (bands p)) then begin
    let k = band p u in
    for i = p.starts.(k) to p.starts.(k + 1) - 1 do
      let u1 = p.edges.(4 * i) and v1 = p.edges.((4 * i) + 1) and u2 = p.edges.((4 * i) + 2) and v2 = p.edges.((4 * i) + 3) in
      let right = u2 -. u1 and up = v2 -. v1 in
      let above = (right *. (v -. v1)) -. (up *. (u -. u1)) in
      if is_near ~near:p.near ~above ~right ~up u v u1 v1 u2 v2 then
        if p.near > 0. || right = 0. || up = 0. || (u = u1 && v = v1) || (u = u2 && v = v2) then on := !on lor if (du *. right) +. (dv *. up) >= 0. then 2 else 1
        (* on the plane MongoDB gives a slanting border to what is to the left of it *)
        else ( if right > 0. = (up > 0.) then around := !around + if right > 0. then 1 else -1)
      else if u1 <= u then ( if u < u2 && above > 0. then incr around)
      else if u2 <= u && above < 0. then decr around
    done
  end;
  (!around * 4) + !on

let comes_near p u v near =
  let left = u -. near and right = u +. near in
  v +. near >= p.low && v -. near <= p.high && right >= p.from && left <= p.from +. (p.width *. float_of_int (bands p))
  &&
  let until = p.starts.(band p right + 1) in
  let rec go i =
    i < until
    && ((let u1 = p.edges.(4 * i) and v1 = p.edges.((4 * i) + 1) and u2 = p.edges.((4 * i) + 2) and v2 = p.edges.((4 * i) + 3) in
         let right = u2 -. u1 and up = v2 -. v1 in
         is_near ~near ~above:((right *. (v -. v1)) -. (up *. (u -. u1))) ~right ~up u v u1 v1 u2 v2)
        || go (i + 1))
  in
  go p.starts.(band p left)

let where p u v ~du ~dv =
  let seen = look p u v ~du ~dv in
  if seen land 2 <> 0 then Along else if seen land 1 <> 0 then Against else if (seen asr 2) land p.counts <> 0 then Inside else Outside

let is_in p u v = match where p u v ~du:0. ~dv:0. with Along | Inside -> true | Against | Outside -> false

let has t (p : Globe.t) =
  match t with
  | Cap a -> let c = Globe.chord p { x = a.(0); y = a.(1); z = a.(2) } in c >= a.(3) && c <= a.(4)
  | Round pieces ->
    let face = Cube.face p in
    let q = Cube.toward face p in
    List.exists (fun piece -> piece.face = face && is_in piece (q.x /. q.z) (q.y /. q.z)) pieces
  | Box _ | Disc _ | Flat _ -> false

let far x y x' y' = let dx = x -. x' and dy = y -. y' in sqrt ((dx *. dx) +. (dy *. dy))

let holds t x y =
  match t with
  | Box a -> x >= a.(0) && y >= a.(1) && x <= a.(2) && y <= a.(3)
  | Disc a -> let d = far x y a.(0) a.(1) in d >= a.(2) && d <= a.(3)
  | Flat piece -> is_in piece x y
  | Cap _ | Round _ -> Globe.is_on x y && has t (Globe.point x y)

(* ---- their edges ------------------------------------------------------------------------------------------------ *)

type edge = { u1 : float; v1 : float; u2 : float; v2 : float }

let edge p i = { u1 = p.edges.(4 * i); v1 = p.edges.((4 * i) + 1); u2 = p.edges.((4 * i) + 2); v2 = p.edges.((4 * i) + 3) }

let each p f =
  for k = 0 to bands p - 1 do
    for i = p.starts.(k) to p.starts.(k + 1) - 1 do
      let e = edge p i in
      if p.names.(i) >= 0 && band p (lesser e.u1 e.u2 -. p.near) = k then f i e
    done
  done

let beside p e f =
  let left = lesser e.u1 e.u2 -. p.near and right = greater e.u1 e.u2 +. p.near in
  if right >= p.from && left <= p.from +. (p.width *. float_of_int (bands p)) then
    for i = p.starts.(band p left) to p.starts.(band p right + 1) - 1 do if p.names.(i) >= 0 then f (edge p i) done

let pairs p f =
  let all = Array.length p.names in
  let lows = Array.make all 0. and highs = Array.make all 0. in
  for i = 0 to all - 1 do
    let v1 = p.edges.((4 * i) + 1) and v2 = p.edges.((4 * i) + 3) in
    lows.(i) <- lesser v1 v2;
    highs.(i) <- greater v1 v2 +. (2. *. p.near)
  done;
  for k = 0 to bands p - 1 do
    let n = p.starts.(k + 1) - p.starts.(k) in
    let order = Array.make n 0 in
    for i = 0 to n - 1 do order.(i) <- p.starts.(k) + i done;
    (* from below to above, where there are many: then nothing touches an edge that begins higher than it ends *)
    if n > few then Array.sort (fun i j -> Float.compare lows.(i) lows.(j)) order;
    for at = 0 to n - 1 do
      let i = order.(at) and next = ref (at + 1) in
      while !next < n do
        let j = order.(!next) in
        if lows.(j) <= highs.(i) then (if highs.(j) >= lows.(i) then f i j) else if n > few then next := n;
        incr next
      done
    done
  done

let around_left p i =
  let e = edge p i in
  let du = e.u2 -. e.u1 and dv = e.v2 -. e.v1 in
  (look p (e.u1 +. (0.5 *. du)) (e.v1 +. (0.5 *. dv)) ~du ~dv asr 2) + if du > 0. || (du = 0. && dv > 0.) then 1 else 0
