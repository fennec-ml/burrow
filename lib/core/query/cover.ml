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

let%fixture any width = Random.float (2. *. width) -. width

(* as many near the poles and the date line, and in one town, as anywhere *)
let%fixture place () =
  match Random.int 5 with
  | 0 -> (any 180., Float.copy_sign (90. -. (10. ** any 3.)) (any 1.) |> Float.max (-90.) |> Float.min 90.)
  | 1 -> (Float.copy_sign (180. -. Random.float 0.1) (any 1.), any 90.)
  | 2 -> (13.4 +. any 0.1, 52.5 +. any 0.1)
  | _ -> (any 180., any 90.)

let%fixture point (x, y) = Globe.point x y

(* corners around a middle, by their angle *)
let%fixture ring (x, y) far n =
  let corner i =
    let angle = 2. *. Float.pi *. float_of_int i /. float_of_int n and far = far *. (0.4 +. Random.float 0.6) in
    point (Float.max (-180.) (Float.min 180. (x +. (far *. cos angle))), Float.max (-90.) (Float.min 90. (y +. (far *. sin angle))))
  in
  Array.init n corner

let%fixture on_sphere_of_places () =
  let middle = place () and far = 10. ** (Random.float 5. -. 3.5) in
  let circle ~least = Area.cap (point middle) ~least ~most:(Globe.chord_of (far *. Float.pi /. 180.)) in
  match Random.int 6 with
  | 0 -> circle ~least:(Globe.chord_of (0.5 *. far *. Float.pi /. 180.))
  | 1 | 2 -> circle ~least:0.
  | 3 -> Area.round [ Area.figure (Line (ring middle far 5)) ]
  | 4 -> Area.round [ Area.figure (Point (point middle)); Area.figure (Shape.polygon [ ring (place ()) far 20 ]) ]
  | _ -> Area.round [ Area.figure (Shape.polygon [ ring middle far (3 + Random.int 40) ]) ]

let%fixture covering_has_all ~frame ~area ~cell ~is_on ~is_in =
  for _ = 1 to 300 do
    let area = area () in
    let cells = cells frame [ area ] ~most:(4 + Random.int 60) in
    let bounds = List.map (fun (c, inside) -> (Cell.first c, Cell.behind c, inside)) cells in
    let rec in_order = function (_, a, _) :: ((b, _, _) :: _ as rest) -> a <= b && in_order rest | _ -> true in
    Hunt_unit.check "one behind the other" (in_order bounds);
    let middles = List.map (fun ((c : Cell.t), _) -> (c.face, Cell.middle frame c, Cell.half frame c)) cells in
    for _ = 1 to 100 do
      (* most of them near the border of one of the cells *)
      let face, (u, v), half = match middles with [] -> ((List.hd (Cell.faces frame)).face, (0., 0.), 1.) | l -> List.nth l (Random.int (List.length l)) in
      let u = u +. any (1.5 *. half) and v = v +. any (1.5 *. half) in
      let key = Cell.point (cell face u v) in
      let found = List.find_opt (fun (first, behind, _) -> first <= key && key < behind) bounds in
      match (found, is_in area face u v) with
      | _ when not (is_on u && is_on v) -> ()
      | None, true -> Hunt_unit.fail "a point of the area is in no cell"
      | Some (_, _, true), false -> Hunt_unit.fail "a cell is not inside"
      | _ -> ()
    done
  done

let%test_unit "all points of an area are in its cells, on the sphere [budget 200ms: points and areas by chance]" =
  Random.init 1;
  let at face u v = Cube.from face (Globe.unit { x = u; y = v; z = 1. }) in
  covering_has_all ~frame:Cell.sphere ~area:on_sphere_of_places ~cell:(fun face u v -> Cell.of_point (at face u v)) ~is_on:(fun _ -> true) ~is_in:(fun area face u v -> Area.at_point area (at face u v) <> Outside)

let%fixture near (x, y) far = Float.max (-180.) (Float.min 180. (x +. any far)), Float.max (-90.) (Float.min 90. (y +. any far))

let%fixture on_plane () =
  let ((x, y) as middle) = (any 180., any 180.) and far = 10. ** (Random.float 5. -. 3.) in
  match Random.int 3 with
  | 0 -> Area.Box [| x; y; x +. far; y +. (2. *. far) |]
  | 1 -> Disc [| x; y; (if Random.bool () then 0. else 0.5 *. far); far |]
  | _ -> Area.flat (Array.init (3 + Random.int 20) (fun _ -> near middle far))

let%test_unit "and on the plane" =
  Random.init 2;
  let frame = Cell.plane ~from:(-200.) ~until:200. in
  covering_has_all ~frame ~area:on_plane ~cell:(fun _ x y -> Cell.on_plane frame x y) ~is_on:(fun x -> Float.abs x < 200.) ~is_in:(fun area _ x y -> Area.at area x y <> Outside)

(* as one comes to them from the whole faces: the first one is divided, and those of its parts that are on the border wait behind all others *)
let%fixture from_above frame areas ~most =
  let sides cells = List.filter_map (fun cell -> match side frame areas cell with Outside -> None | side -> Some (cell, side = Inside)) cells in
  let rec divide n found = function
    | [] -> found
    | ((cell : Cell.t), _) :: rest when n + 3 > most || cell.level = Cell.deepest -> divide n ((cell, false) :: found) rest
    | (cell, _) :: rest ->
      let parts = sides (Cell.parts cell) in
      let inside, border = List.partition snd parts in
      divide (n - 1 + List.length parts) (inside @ found) (rest @ border)
  in
  let inside, border = List.partition snd (List.rev (sides (Cell.faces frame))) in
  let cells = divide (List.length inside + List.length border) inside border in
  List.sort (fun (a, _) (b, _) -> String.compare (Cell.first a) (Cell.first b)) cells

(* a place and a size of which a face or one of its cells may have its border there *)
let%fixture on_a_line (frame : Cell.frame) =
  let line () = let level = Random.int 12 in (float_of_int (Random.int ((1 lsl level) + 1)) /. float_of_int (1 lsl level)) +. if Random.bool () then 0. else any (10. ** -.Random.float 10.) in
  let at () = frame.from +. (frame.width *. line ()) in
  (at (), at (), frame.width *. (10. ** -.Random.float 11.))

let%test_unit "a covering that begins near an area is the one from above [budget 1000ms: 3,000 areas, each covered twice]" =
  Random.init 7;
  let same ?(more = []) frame area =
    let areas = area :: more and most = if Random.bool () then 16 else 1 + Random.int 40 in
    let cells = cells frame areas ~most in
    Hunt_unit.check "the same cells" (cells = from_above frame areas ~most);
    let is_of (cell, inside) area = match side frame [ area ] cell with Outside -> false | Border -> not inside | Inside -> true in
    Hunt_unit.check "each is of all areas" (List.for_all (fun cell -> List.for_all (is_of cell) areas) cells)
  in
  for _ = 1 to 3000 do
    same Cell.sphere (on_sphere_of_places ());
    (let u, v, far = on_a_line Cell.sphere in
     let middle = Globe.unit (Cube.from (Random.int Cube.faces) { x = u; y = v; z = 1. }) in
     let most = Globe.chord_of far in
     let circle = Area.cap middle ~least:(if Random.int 4 = 0 then Random.float 2. *. most else 0.) ~most in
     same Cell.sphere circle;
     same Cell.sphere circle ~more:[ Area.cap middle ~least:0. ~most:(Random.float 2. *. most) ];
     let corner () = Globe.unit { x = middle.x +. any far; y = middle.y +. any far; z = middle.z +. any far } in
     same Cell.sphere (Area.round [ Area.figure (Line [| middle; corner () |]); Area.figure (Point (corner ())) ]));
    let frame = Cell.plane ~from:(-200.) ~until:200. in
    same frame (on_plane ());
    (* where rounding is more than what a cell is wider for it *)
    let frame = if Random.bool () then frame else Cell.plane ~from:1e6 ~until:1000001. in
    let x, y, far = on_a_line frame in
    same frame (match Random.int 3 with 0 -> Box [| x; y; x +. far; y +. far |] | 1 -> Disc [| x; y; 0.; far |] | _ -> Area.flat [| (x, y); (x +. far, y); (x, y -. far) |])
  done

let%test_unit "a covering is not much larger than what it covers [budget 250ms: the mean of many areas]" =
  Random.init 9;
  let size (cell, _) =
    let u, v = Cell.middle Cell.sphere cell and width = 2. *. Cell.half Cell.sphere cell in
    width *. width /. ((1. +. (u *. u) +. (v *. v)) ** 1.5)
  in
  (* a circle, or a ring, and how many times as large its cells may be on average *)
  let larger ~hole ~cells:some far most =
    let all = Globe.chord_of far and n = 300 in
    let least = hole *. all in
    let one _ =
      let covering = cells Cell.sphere [ Area.cap (point (place ())) ~least ~most:all ] ~most:some in
      List.fold_left (fun sum cell -> sum +. size cell) 0. covering /. (Float.pi *. (all -. least))
    in
    let mean = List.fold_left (+.) 0. (List.init n one) /. float_of_int n in
    if mean > most then Hunt_unit.fail (Printf.sprintf "%g times as large, with %g and %d cells" mean far some)
  in
  larger ~hole:0. ~cells:16 1e-5 2.4;
  larger ~hole:0. ~cells:16 0.5 2.7;
  larger ~hole:0. ~cells:200 0.01 1.2;
  larger ~hole:0.8 ~cells:200 0.01 2.4

let%test_unit "what is inside of a figure is so whatever else is there [budget 300ms: figures by chance]" =
  Random.init 8;
  for _ = 1 to 300 do
    let middle = place () and far = 10. ** (Random.float 3. -. 2.) in
    let one = Area.figure (Shape.polygon [ ring middle far 20 ]) and other = Area.figure (Line (ring middle (0.5 *. far) 5)) in
    let is_inside figures cell = side Cell.sphere [ Area.round figures ] cell = Inside in
    let cells = cells Cell.sphere [ Area.round [ one ] ] ~most:60 in
    List.iter (fun (cell, _) -> Hunt_unit.check "the same" (is_inside [ one ] cell = is_inside [ one; other ] cell)) cells
  done

let%test_unit "a circle on the sphere is found in degrees, too [budget 200ms: circles by chance]" =
  Random.init 3;
  let frame = Cell.plane ~from:(-180.) ~until:180. in
  for _ = 1 to 300 do
    let ((x, y) as middle) = place () and far = 10. ** (Random.float 5. -. 3.) in
    let area = Area.cap (point middle) ~least:0. ~most:(Globe.chord_of (far *. Float.pi /. 180.)) in
    let bounds = List.map (fun (c, _) -> (Cell.first c, Cell.behind c)) (cells frame [ area ] ~most:20) in
    for _ = 1 to 100 do
      let x, y = if Random.bool () then place () else near (x, y) (2. *. far) in
      let key = Cell.point (Cell.on_plane frame x y) in
      if Area.at area x y <> Outside && not (List.exists (fun (first, behind) -> first <= key && key < behind) bounds) then Hunt_unit.fail (Printf.sprintf "%g %g is not found" x y)
    done
  done
