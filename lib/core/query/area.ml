type piece = {
  face : int;
  around : int;
  counts : int;
  near : float;
  from : float;
  until : float;
  width : float;
  low : float;
  high : float;
  starts : int array;
  edges : float array;
  names : int array;
}

type t = Box of float array | Disc of float array | Flat of piece | Cap of float array | Round of piece list
type figure = { shape : Shape.t; circle : Globe.circle; pieces : unit -> piece list }

(* The width of the largest {!Leaf} on a face of the cube, and a little more: a border that is farther away does not touch the square
   that a point is in. *)
let near = 2.5e-9

let lesser (a : float) b = if a < b then a else b
let greater (a : float) b = if a > b then a else b

(* ---- edges, before they are a piece ------------------------------------------------------------------ *)

type lines = { mutable n : int; mutable ends : float array; mutable owners : int array }

let few = 8
let no_lines () = { n = 0; ends = [||]; owners = [||] }

let[@inline] add l name u1 v1 u2 v2 =
  if l.n = Array.length l.owners then begin
    let more = Int.max few l.n in
    l.ends <- Array.append l.ends (Array.make (4 * more) 0.);
    l.owners <- Array.append l.owners (Array.make more 0)
  end;
  let at = 4 * l.n in
  l.ends.(at) <- u1;
  l.ends.(at + 1) <- v1;
  l.ends.(at + 2) <- u2;
  l.ends.(at + 3) <- v2;
  l.owners.(l.n) <- name;
  l.n <- l.n + 1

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
  { face; around; counts; near; from; until; width; low = !low; high = !high; starts; edges; names }

(* ---- shapes on the faces ----------------------------------------------------------------------------------- *)

(* A face goes on for some metres behind its border, so that what is near that is seen from both sides. It is not as much to the
   sides as up and down: many an edge leads exactly to a corner of the cube, and one that is near the corner of what is seen here
   would have it on one side or the other as rounding will. *)
let reach = 1.000001
let reach_up = 1.000002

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
  let right = reach *. a.z and right' = reach *. b.z and up = reach_up *. a.z and up' = reach_up *. b.z in
  keep (right -. a.x) (right' -. b.x);
  keep (right +. a.x) (right' +. b.x);
  keep (up -. a.y) (up' -. b.y);
  if !from < !until then begin
    let at t = if t = 0. then a else if t = 1. then b else plus a (times t (minus b a)) in
    let height p = Unfused.add p.y reach_up p.z in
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

(* [turned]: from the end of each edge to its start *)
let edges ?(turned = false) lines name points ~closed =
  let n = Array.length points in
  let see p = let face = Cube.face p in (face, Cube.toward face p) in
  let last = ref (see points.(0)) in
  for i = 0 to if closed then n - 1 else n - 2 do
    let j = if i + 1 = n then 0 else i + 1 in
    let before = !last in
    last := see points.(j);
    let (f, a), (g, b) = if turned then (!last, before) else (before, !last) in
    if f = g && is_within a && is_within b then add lines.(f) (name + i) (a.x /. a.z) (a.y /. a.z) (b.x /. b.z) (b.y /. b.z)
    else
      let a, b = if turned then (points.(j), points.(i)) else (points.(i), points.(j)) in
      let between a b = Array.iteri (fun face lines -> clip lines face (name + i) a b) lines in
      (* The way between two points is seen as the straight line between them, but not well if that leads through the middle of the
         earth. Between opposite points it goes where {!Side} moves them to. *)
      if Globe.dot a b >= 0. then between a b
      else
        let middle = Globe.(if same a (times (-1.) b) then { x = 1.; y = 0.; z = 0. } else unit (plus a b)) in
        between a middle;
        between middle b
  done;
  name + n

(* the corner of a face from which one goes right and up *)
let corners = Array.init Cube.faces (fun face -> Globe.unit (Cube.from face { x = -.reach; y = -.reach_up; z = 1. }))

(* What is inside is to the left of every border here, also of that of a hole. *)
let borders lines name (shape : Shape.t) =
  let border name (ring : Ring.t) ~turned = edges lines name ring.points ~closed:true ~turned in
  match shape with
  | Polygon rings -> fst (List.fold_left (fun (name, turned) ring -> (border name ring ~turned, true)) (name, false) rings)
  | Drawn { border = ring; is_inside } -> border name ring ~turned:(not is_inside)
  | Point _ | Line _ -> name

let pieces shapes =
  let filled = Array.init Cube.faces (fun _ -> no_lines ()) and others = Array.init Cube.faces (fun _ -> no_lines ()) in
  let _ : int = List.fold_left (borders filled) 0 shapes in
  let other name : Shape.t -> int = function
    | Point p -> edges others name [| p; p |] ~closed:false
    | Line l -> edges others name l ~closed:false
    | Polygon _ | Drawn _ -> name
  in
  let _ : int = List.fold_left other 0 shapes in
  let on_faces lines around counts =
    let each face = if lines.(face).n = 0 && around.(face) = 0 then None else Some (piece ~face ~around:around.(face) ~counts ~near lines.(face)) in
    List.filter_map each (List.init Cube.faces Fun.id)
  in
  (* how many polygons have each corner inside *)
  let around = Array.map (fun corner -> List.length (List.filter (fun shape -> Shape.holds shape corner) shapes)) corners in
  on_faces filled around (-1) @ on_faces others (Array.make Cube.faces 0) 0

let figure (shape : Shape.t) =
  let made = Once.make (fun () -> pieces [ (match shape with Drawn { border; _ } -> Polygon [ border ] | Point _ | Line _ | Polygon _ -> shape) ]) in
  { shape; circle = Shape.circle shape; pieces = (fun () -> Once.get made) }

let round = function
  | [ { shape = Point _ | Line _ | Polygon _; pieces; _ } ] -> Round (pieces ())
  | figures -> Round (pieces (List.map (fun f -> f.shape) figures))

let flat corners =
  let lines = no_lines () and n = Array.length corners in
  Array.iteri (fun i (x, y) -> let x', y' = corners.(if i + 1 = n then 0 else i + 1) in add lines i x y x' y') corners;
  Flat (piece ~face:Cube.faces ~around:0 ~counts:1 ~near:0. lines)

let cap (c : Globe.t) ~least ~most = Cap [| c.x; c.y; c.z; least; most |]

(* ---- points in them ------------------------------------------------------------------------------------------ *)

type where = Outside | Border | Inside

let bands p = Array.length p.starts - 1
let[@inline] band p u = band ~from:p.from ~width:p.width ~bands:(bands p) u

(* whether an edge comes into the square around a point, so wide to each side; [above] is how far above the edge the point is,
   times the length of that *)
let[@inline] is_near ~near ~above ~right ~up u v u1 v1 u2 v2 =
  Float.abs above <= near *. (Float.abs right +. Float.abs up)
  && u >= lesser u1 u2 -. near && u <= greater u1 u2 +. near && v >= lesser v1 v2 -. near && v <= greater v1 v2 +. near

(* On the plane a border that leads straight up or to the side is in the area, with its corners. A slanting one belongs to what is to
   the left of it. *)
let on_straight u v u1 v1 u2 v2 =
  (u = u1 && v = v1) || (u = u2 && v = v2) || (u1 = u2 && u = u1 && v >= lesser v1 v2 && v <= greater v1 v2) || (v1 = v2 && v = v1 && u >= lesser u1 u2 && u <= greater u1 u2)

(* Between the heights of its ends it is asked as MongoDB does, for on a slanting border rounding decides. *)
let is_above u v u1 v1 u2 v2 =
  v > greater v1 v2 || (v >= lesser v1 v2 && u <= ((v -. v1) *. (u2 -. u1) /. (v2 -. v1)) +. u1 = (u2 > u1 = (v2 > v1)))

(* How often the border goes around a point: every edge below it counts, in one direction or the other. *)
let in_piece p u v =
  let on_border = ref false and around = ref p.around in
  if u >= p.from && u <= p.until then begin
    let k = band p u in
    for i = p.starts.(k) to p.starts.(k + 1) - 1 do
      let u1 = p.edges.(4 * i) and v1 = p.edges.((4 * i) + 1) and u2 = p.edges.((4 * i) + 2) and v2 = p.edges.((4 * i) + 3) in
      let right = u2 -. u1 and up = v2 -. v1 in
      let above = Unfused.products right (v -. v1) (-.up) (u -. u1) in
      let on_plane = p.near = 0. in
      if if on_plane then on_straight u v u1 v1 u2 v2 else is_near ~near:p.near ~above ~right ~up u v u1 v1 u2 v2 then on_border := true
      else if ((u1 <= u && u < u2) || (u2 <= u && u < u1)) && if on_plane then is_above u v u1 v1 u2 v2 else above > 0. = (right > 0.) then
        around := !around + if right > 0. then 1 else -1
    done
  end;
  if !on_border then Border else if !around land p.counts <> 0 then Inside else Outside

let comes_near p u v near =
  let left = u -. near and right = u +. near in
  v +. near >= p.low && v -. near <= p.high && right >= p.from && left <= p.until
  &&
  let until = p.starts.(band p right + 1) in
  let rec go i =
    i < until
    && ((let u1 = p.edges.(4 * i) and v1 = p.edges.((4 * i) + 1) and u2 = p.edges.((4 * i) + 2) and v2 = p.edges.((4 * i) + 3) in
         let right = u2 -. u1 and up = v2 -. v1 in
         is_near ~near ~above:(Unfused.products right (v -. v1) (-.up) (u -. u1)) ~right ~up u v u1 v1 u2 v2)
        || go (i + 1))
  in
  go p.starts.(band p left)

let in_pieces pieces p =
  let face = Cube.face p in
  let q = Cube.toward face p in
  let see found piece = if found = Inside || piece.face <> face then found else match in_piece piece (q.x /. q.z) (q.y /. q.z) with Outside -> found | where -> where in
  List.fold_left see Outside pieces

let in_figure f p = in_pieces (f.pieces ()) p
let certain is_in = if is_in then Inside else Outside

let at_point t (p : Globe.t) =
  match t with
  | Cap a ->
    (* 4 is the other end of the earth, if rounding does not put it farther away *)
    let c = lesser 4. (Globe.chord p { x = a.(0); y = a.(1); z = a.(2) }) in
    if c < a.(3) || c > a.(4) then Outside else if sqrt c +. (2. *. near) < sqrt a.(4) then Inside else Border
  | Round pieces -> in_pieces pieces p
  | Box _ | Disc _ | Flat _ -> Outside

let%fixture point (x, y) = Globe.point x y

(* much of a map is drawn in whole degrees: then a point is on the line of an edge, and an edge on the diagonal of a face *)
let%test_unit "a point is inside or not, whichever corner is the first [budget 400ms: 20,000 polygons]" =
  Random.init 5;
  let one_of l = List.nth l (Random.int (List.length l)) in
  let on_map (x, y) = float_of_int (if x > 180 then x - 360 else if x < -180 then x + 360 else x), float_of_int (Int.max (-90) (Int.min 90 y)) in
  for _ = 1 to 20_000 do
    let w = 1 + Random.int 60 and h = 1 + Random.int 60 in
    let x = one_of [ -135; -45; 45; 135; -90; 0; -135 - w; 45 - w; Random.int 300 - 180; Random.int 300 - 180 ] and y = -Random.int (h + 1) in
    let between = x + (w / 2) in
    let corners = if w = 1 || Random.bool () then [ (x, y); (x + w, y); (x + w, y + h); (x, y + h) ] else [ (x, y); (between, y); (x + w, y); (x + w, y + h); (x, y + h) ] in
    let ring = Array.of_list (List.map (fun corner -> point (on_map corner)) (if Random.bool () then corners else List.rev corners)) in
    let at =
      if Random.bool () then (Random.int 361 - 180, Random.int 181 - 90)
      else (one_of [ x; x + w; between; x - 3; x + w + 3; x + 179; between - 180 ], one_of [ y; y + h; 0; y - 2; y + h + 2; -y ])
    in
    let p = point (on_map at) and n = Array.length ring in
    let from i = Shape.polygon [ Array.init n (fun j -> ring.((i + j) mod n)) ] in
    let holds = List.init n (fun i -> Shape.holds (from i) p) in
    let answers = match at_point (round [ figure (from 0) ]) p with Border -> holds | where -> (where = Inside) :: holds in
    if List.length (List.sort_uniq Bool.compare answers) > 1 then
      Hunt_unit.fail (String.concat " " (List.map (fun (x, y) -> Printf.sprintf "[%d,%d]" x y) (at :: corners)))
  done

let far x y x' y' = let dx = x -. x' and dy = y -. y' in sqrt (Unfused.products dx dx dy dy)

(* To the side of the middle, and above and below it, MongoDB adds the radius instead of subtracting the numbers of the points: that
   rounds in another way, so that all of [0, 0.1], [1, 1.1] and [2, 2.1] are as far apart as 0.1. *)
let is_in_disc x y x' y' radius =
  if x = x' then lesser y y' +. radius >= greater y y' else if y = y' then lesser x x' +. radius >= greater x x' else far x y x' y' <= radius

let at t x y =
  match t with
  | Box a -> certain (x >= a.(0) && y >= a.(1) && x <= a.(2) && y <= a.(3))
  | Disc a -> certain (is_in_disc x y a.(0) a.(1) a.(3) && far x y a.(0) a.(1) >= a.(2))
  | Flat piece -> certain (in_piece piece x y <> Outside)
  | Cap _ | Round _ -> if Globe.is_on x y then at_point t (Globe.point x y) else Outside

let%test_unit "what is drawn on the plane has its border, too" =
  Random.init 6;
  let number () = float_of_int (Random.int 2001 - 1000) /. 100. in
  for _ = 1 to 5000 do
    let a = number () and b = number () and c = number () and d = number () in
    let west = Float.min a b and east = Float.max a b and south = Float.min c d and north = Float.max c d in
    let area = flat [| (west, south); (east, south); (east, north); (west, north) |] in
    let is_in (x, y) = if at area x y = Outside then Hunt_unit.fail (Printf.sprintf "%g %g is not in %g..%g %g..%g" x y west east south north) in
    let across = (west +. east) /. 2. and up = (south +. north) /. 2. in
    if west < east && south < north then List.iter is_in [ (west, up); (east, up); (across, south); (across, north); (west, south); (east, south); (east, north); (west, north) ]
  done

(* ---- edges that may touch ----------------------------------------------------------------------------------------- *)

type edge = { name : int; left : float; right : float; low : float; high : float }

(* with some room on each side *)
let edge p i =
  let u1 = p.edges.(4 * i) and v1 = p.edges.((4 * i) + 1) and u2 = p.edges.((4 * i) + 2) and v2 = p.edges.((4 * i) + 3) in
  { name = p.names.(i); left = lesser u1 u2 -. p.near; right = greater u1 u2 +. p.near; low = lesser v1 v2 -. p.near; high = greater v1 v2 +. p.near }

let beside p e f =
  if e.right >= p.from && e.left <= p.until then
    for i = p.starts.(band p e.left) to p.starts.(band p e.right + 1) - 1 do
      let v1 = p.edges.((4 * i) + 1) and v2 = p.edges.((4 * i) + 3) in
      if p.names.(i) >= 0 && lesser v1 v2 <= e.high && greater v1 v2 >= e.low then f p.names.(i)
    done

let pairs a b f =
  let on_face p q =
    for k = 0 to bands q - 1 do
      for i = q.starts.(k) to q.starts.(k + 1) - 1 do
        let e = edge q i in
        (* once, though it is in several bands *)
        if e.name >= 0 && band q e.left = k then beside p e (fun name -> f name e.name)
      done
    done
  in
  List.iter (fun q -> List.iter (fun p -> if p.face = q.face then on_face p q) (a.pieces ())) (b.pieces ())

(* Those whose rectangles touch, with some room around them. Where there are many in a band, they are taken from below to above: then
   nothing touches an edge that begins higher than it ends. *)
let own_pairs a f =
  let in_band { edges = e; names; starts; near; _ } k =
    let first = starts.(k) and n = starts.(k + 1) - starts.(k) and room = 2. *. near in
    let low i = lesser e.((4 * i) + 1) e.((4 * i) + 3) in
    let is_sorted = n > 4 * few in
    let order = if is_sorted then Array.init n (fun i -> first + i) else [||] in
    if is_sorted then Array.sort (fun i j -> Float.compare (low i) (low j)) order;
    let nth i = if is_sorted then order.(i) else first + i in
    for i = 0 to n - 2 do
      let edge = nth i and next = ref (i + 1) in
      let u1 = e.(4 * edge) and v1 = e.((4 * edge) + 1) and u2 = e.((4 * edge) + 2) and v2 = e.((4 * edge) + 3) in
      let left = lesser u1 u2 -. room and right = greater u1 u2 +. room and low = lesser v1 v2 -. room and high = greater v1 v2 +. room in
      while !next < n do
        let other = nth !next in
        let v1 = e.((4 * other) + 1) and v2 = e.((4 * other) + 3) in
        (if lesser v1 v2 > high then (if is_sorted then next := n)
         else if greater v1 v2 >= low then
           let u1 = e.(4 * other) and u2 = e.((4 * other) + 2) in
           if lesser u1 u2 <= right && greater u1 u2 >= left && names.(edge) >= 0 && names.(other) >= 0 then f names.(edge) names.(other));
        incr next
      done
    done
  in
  List.iter (fun p -> for k = 0 to bands p - 1 do in_band p k done) (a.pieces ())
