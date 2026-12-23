open Unfused

type side = Area.where = Outside | Border | Inside

(* between which two numbers something is, against the bounds of an area *)
let between ~nearest ~farthest ~least ~most =
  if nearest > most || farthest < least then Outside else if nearest >= least && farthest <= most then Inside else Border

(* ---- the distance of a cell from a point: at least, and at most ------------------------------------------------ *)

(* A side of the cell is on a plane through the middle of the earth, and what is behind that is not nearer than the plane. A
   circle around the middle of the cell has all of it, too. Both as chords. *)
let on_sphere (centre : Globe.t) face u v half =
  let c = Cube.toward face centre in
  let behind a x = Float.abs (add x (-.a) c.z) /. sqrt (add 1. a a) in
  let beyond m x = if x > (m +. half) *. c.z then behind (m +. half) x else if x < (m -. half) *. c.z then behind (m -. half) x else 0. in
  let z = 1. /. sqrt (add (add 1. u u) v v) in
  let radius = sqrt 2. *. half *. add z 0.55 half in
  let far = sqrt (Globe.chord c { x = u *. z; y = v *. z; z }) in
  (Float.max (far -. radius) (Float.max (beyond u c.x) (beyond v c.y)), Float.min 2. (far +. radius))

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

let side (frame : Cell.frame) (area : Area.t) (cell : Cell.t) =
  let u, v = Cell.middle frame cell in
  (* a little more, for what has been rounded *)
  let half = Cell.half frame cell +. if frame.on_plane then 1e-12 *. frame.width else 2. *. Area.near in
  let of_piece (p : Area.piece) =
    if p.face <> cell.face then Outside else if Area.comes_near p u v half then Border else Area.in_piece p u v
  in
  match area with
  | Round pieces ->
    let sides = List.map of_piece pieces in
    if List.mem Inside sides then Inside else if List.mem Border sides then Border else Outside
  | Flat piece -> of_piece piece
  | Box a ->
    if u +. half < a.(0) || v +. half < a.(1) || u -. half > a.(2) || v -. half > a.(3) then Outside
    else if u -. half >= a.(0) && v -. half >= a.(1) && u +. half <= a.(2) && v +. half <= a.(3) then Inside
    else Border
  | Disc a ->
    let dx = Float.abs (u -. a.(0)) and dy = Float.abs (v -. a.(1)) in
    let far f = Area.far (f dx) (f dy) 0. 0. in
    between ~nearest:(far (fun d -> Float.max 0. (d -. half))) ~farthest:(far (( +. ) half)) ~least:a.(2) ~most:a.(3)
  | Cap a when frame.on_plane -> if on_degrees { x = a.(0); y = a.(1); z = a.(2) } u v half > add (sqrt a.(4)) 2. Area.near then Outside else Border
  | Cap a ->
    let nearest, farthest = on_sphere { x = a.(0); y = a.(1); z = a.(2) } cell.face u v half in
    between ~nearest ~farthest ~least:(sqrt a.(3)) ~most:(sqrt a.(4))

let side frame areas cell =
  let both a b = match (a, b) with Outside, _ | _, Outside -> Outside | Inside, Inside -> Inside | _ -> Border in
  List.fold_left (fun known area -> if known = Outside then Outside else both known (side frame area cell)) Inside areas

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
    | None -> List.fold_left (fun all face -> add face all) ([], []) (Cell.faces frame)
    | Some cells ->
      let inside, border = List.partition snd cells in
      (inside, List.sort (fun (a : Cell.t) (b : Cell.t) -> Int.compare a.level b.level) (List.map fst border))
  in
  let found = divide (List.length found + List.length border) found (border, []) in
  List.sort (fun (a, _) (b, _) -> String.compare (Cell.first a) (Cell.first b)) found
