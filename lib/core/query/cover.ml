open Unfused

type side = Area.where = Outside | Border | Inside

let[@inline] lesser (a : float) b = if a < b then a else b
let[@inline] greater (a : float) b = if a > b then a else b

(* between which two numbers something is, against the bounds of an area *)
let[@inline] between ~(nearest : float) ~(farthest : float) ~least ~most =
  if nearest > most || farthest < least then Outside else if nearest >= least && farthest <= most then Inside else Border

(* ---- the distance of a cell from a point: at least, and at most ------------------------------------------------ *)

(* how far a point is from what is on the other side of a plane *)
let[@inline] behind a x z = Float.abs (add x (-.a) z) /. sqrt (add 1. a a)
let[@inline] beyond m half x z = if x > (m +. half) *. z then behind (m +. half) x z else if x < (m -. half) *. z then behind (m -. half) x z else 0.

(* A side of the cell is on a plane through the middle of the earth, and what is behind that is not nearer than the plane. A
   circle around the middle of the cell has all of it, too. Both as chords. *)
let[@inline] on_sphere (c : Globe.t) u v half ~least ~most =
  let z = 1. /. sqrt (add (add 1. u u) v v) in
  let radius = sqrt 2. *. half *. add z 0.55 half in
  let x = add c.x (-.u) z and y = add c.y (-.v) z and deep = c.z -. z in
  let far = sqrt (add (products x x y y) deep deep) in
  between ~nearest:(greater (far -. radius) (greater (beyond u half c.x c.z) (beyond v half c.y c.z))) ~farthest:(lesser 2. (far +. radius)) ~least ~most

(* A cell of the plane, whose sides are degrees. The nearest point of it is on the meridian of the centre, or on the nearer one of
   its two sides: where that is nearest, or else at one of its ends, for the way can lead over a pole. *)
let on_degrees (centre : Globe.t) lng lat half =
  let degree = Float.pi /. 180. in
  let apart = Float.abs (Float.rem (lng -. (Float.atan2 centre.y centre.x /. degree)) 360.) in
  let apart = degree *. Float.max 0. (Float.min apart (360. -. apart) -. half) in
  let flat = sqrt (Float.max 0. (add 1. centre.z (-.centre.z))) in
  let least = degree *. (lat -. half) and most = degree *. (lat +. half) in
  let chord lat = Globe.chord { x = flat; y = 0.; z = centre.z } { x = Sine.cos lat *. Sine.cos apart; y = Sine.cos lat *. Sine.sin apart; z = Sine.sin lat } in
  let nearest = Float.atan2 centre.z (flat *. Sine.cos apart) in
  sqrt (if nearest > least && nearest < most then chord nearest else Float.min (chord least) (chord most))

(* ---- what an area has of a cell --------------------------------------------------------------------------------- *)

let of_piece (cell : Cell.t) u v half (p : Area.piece) =
  if p.face <> cell.face then Outside else if Area.comes_near p u v half then Border else Area.in_piece p u v

(* so much wider a cell is taken to each side, for what has been rounded *)
let room (frame : Cell.frame) = if frame.on_plane then 1e-12 *. frame.width else 2. *. Area.near

let side (frame : Cell.frame) (area : Area.t) (cell : Cell.t) =
  let half = Cell.half frame cell in
  let u = Cell.along frame half cell.x and v = Cell.along frame half cell.y in
  let half = half +. room frame in
  match area with
  | Round pieces ->
    let see found piece = if found = Inside then found else match of_piece cell u v half piece with Outside -> found | side -> side in
    List.fold_left see Outside pieces
  | Flat piece -> of_piece cell u v half piece
  | Box a ->
    if u +. half < a.(0) || v +. half < a.(1) || u -. half > a.(2) || v -. half > a.(3) then Outside
    else if u -. half >= a.(0) && v -. half >= a.(1) && u +. half <= a.(2) && v +. half <= a.(3) then Inside
    else Border
  | Disc a ->
    let x = Float.abs (u -. a.(0)) and y = Float.abs (v -. a.(1)) in
    let near d = greater 0. (d -. half) in
    between ~nearest:(Area.far (near x) (near y) 0. 0.) ~farthest:(Area.far (half +. x) (half +. y) 0. 0.) ~least:a.(2) ~most:a.(3)
  | Cap a when frame.on_plane -> if on_degrees { x = a.(0); y = a.(1); z = a.(2) } u v half > add (sqrt a.(4)) 2. Area.near then Outside else Border
  | Cap a -> on_sphere (Cube.toward cell.face { x = a.(0); y = a.(1); z = a.(2) }) u v half ~least:(sqrt a.(3)) ~most:(sqrt a.(4))

let side frame areas cell =
  let both a b = match (a, b) with Outside, _ | _, Outside -> Outside | Inside, Inside -> Inside | _ -> Border in
  match areas with
  | [ area ] -> side frame area cell
  | areas -> List.fold_left (fun known area -> if known = Outside then Outside else both known (side frame area cell)) Inside areas

(* ---- where to begin --------------------------------------------------------------------------------------------- *)

(* The part of a face that has all of an area, if it is on no other one. What has a corner of a face inside is on others, too. *)
let rec part (frame : Cell.frame) (area : Area.t) =
  match area with
  | Box a -> Some (Cube.faces, a.(0), a.(1), a.(2), a.(3))
  | Disc a -> Some (Cube.faces, a.(0) -. a.(3), a.(1) -. a.(3), a.(0) +. a.(3), a.(1) +. a.(3))
  | Flat p -> part frame (Round [ p ])
  | Round (p :: more) when List.for_all (fun (q : Area.piece) -> q.face = p.face) more ->
    let edge one f = List.fold_left (fun n q -> one n (f q)) (f p) more in
    Some (p.face, edge lesser (fun q -> q.from), edge lesser (fun q -> q.low), edge greater (fun q -> q.until), edge greater (fun q -> q.high))
  | Cap a when not frame.on_plane ->
    let centre : Globe.t = { x = a.(0); y = a.(1); z = a.(2) } in
    let face = Cube.face centre in
    let c = Cube.toward face centre and far = sqrt a.(4) in
    (* what is no farther than this from the centre is seen no farther than that from where the centre is seen *)
    let wide = far /. (c.z *. (c.z -. far)) in
    let across = wide *. sqrt (products c.x c.x c.z c.z) and up = wide *. sqrt (products c.y c.y c.z c.z) in
    let u = c.x /. c.z and v = c.y /. c.z in
    if c.z > far then Some (face, u -. across, v -. up, u +. across, v +. up) else None
  | Round _ | Cap _ -> None

(* To come from a whole face down to a small area takes many steps, in which most parts of a cell have nothing of it. So it begins with cells that are about as
   large as the area, up to four of one size. They are the ones to which one would come from above, and the covering is the same, unless so few cells are asked
   for that one would stop before. *)
let start (frame : Cell.frame) areas ~most =
  let until = frame.from +. frame.width in
  let more = (2. *. room frame) +. (4e-15 *. greater (Float.abs frame.from) (Float.abs until)) in
  match List.map (part frame) areas with
  | [ Some (face, left, low, right, high) ] when most >= 12 ->
    let left = left -. more and low = low -. more and right = right +. more and high = high +. more in
    if left > frame.from && low > frame.from && right < until && high < until then List.rev (Cell.over frame face ~left ~low ~right ~high) else Cell.faces frame
  | _ -> Cell.faces frame

let cells ?from frame areas ~most =
  let add cell (found, border) = match side frame areas cell with Outside -> (found, border) | Inside -> ((cell, true) :: found, border) | Border -> (found, cell :: border) in
  (* [n] are found, or wait to be divided, the largest first *)
  let rec divide n found = function
    | [], [] -> found
    | [], later -> divide n found (List.rev later, [])
    | (cell : Cell.t) :: rest, later ->
      if n + 3 > most || cell.level = Cell.deepest then divide n ((cell, false) :: found) (rest, later)
      else
        let inside, border = List.fold_left (fun all part -> add part all) ([], []) (Cell.parts cell) in
        divide (n - 1 + List.length inside + List.length border) (inside @ found) (rest, border @ later)
  in
  let found, border =
    match from with
    | None -> List.fold_left (fun all cell -> add cell all) ([], []) (start frame areas ~most)
    | Some cells ->
      let inside, border = List.partition snd cells in
      (inside, List.sort (fun (a : Cell.t) (b : Cell.t) -> Int.compare a.level b.level) (List.map fst border))
  in
  let found = divide (List.length found + List.length border) found (border, []) in
  List.sort (fun (a, _) (b, _) -> Cell.compare a b) found
