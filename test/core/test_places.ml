(* Places as the keys of an index: that they are found in the cells of an area, and in the order of the keys. *)
open Hunt_unit
open Burrow_core
open Query

let any width = Random.float (2. *. width) -. width

(* as many near the poles and the date line, and in one town, as anywhere *)
let place () =
  match Random.int 5 with
  | 0 -> (any 180., Float.copy_sign (90. -. (10. ** any 3.)) (any 1.) |> Float.max (-90.) |> Float.min 90.)
  | 1 -> (Float.copy_sign (180. -. Random.float 0.1) (any 1.), any 90.)
  | 2 -> (13.4 +. any 0.1, 52.5 +. any 0.1)
  | _ -> (any 180., any 90.)

let near (x, y) far = (Float.max (-180.) (Float.min 180. (x +. any far)), Float.max (-90.) (Float.min 90. (y +. any far)))
let point (x, y) = Globe.point x y

(* corners around a middle, by their angle *)
let ring (x, y) far n =
  let corner i =
    let angle = 2. *. Float.pi *. float_of_int i /. float_of_int n and far = far *. (0.4 +. Random.float 0.6) in
    point (Float.max (-180.) (Float.min 180. (x +. (far *. cos angle))), Float.max (-90.) (Float.min 90. (y +. (far *. sin angle))))
  in
  Array.init n corner

let on_sphere () =
  let middle = place () and far = 10. ** (Random.float 5. -. 3.5) in
  let circle ~least = Area.cap (point middle) ~least ~most:(Globe.chord_of (far *. Float.pi /. 180.)) in
  match Random.int 6 with
  | 0 -> circle ~least:(Globe.chord_of (0.5 *. far *. Float.pi /. 180.))
  | 1 | 2 -> circle ~least:0.
  | 3 -> Area.round [ Area.figure (Line (ring middle far 5)) ]
  | 4 -> Area.round [ Area.figure (Point (point middle)); Area.figure (Shape.polygon [ ring (place ()) far 20 ]) ]
  | _ -> Area.round [ Area.figure (Shape.polygon [ ring middle far (3 + Random.int 40) ]) ]

let on_plane () =
  let ((x, y) as middle) = (any 180., any 180.) and far = 10. ** (Random.float 5. -. 3.) in
  match Random.int 3 with
  | 0 -> Area.Box [| x; y; x +. far; y +. (2. *. far) |]
  | 1 -> Disc [| x; y; (if Random.bool () then 0. else 0.5 *. far); far |]
  | _ -> Area.flat (Array.init (3 + Random.int 20) (fun _ -> near middle far))

let covering_has_all ~frame ~area ~cell ~is_on ~is_in =
  for _ = 1 to 300 do
    let area = area () in
    let cells = Cover.cells frame [ area ] ~most:(4 + Random.int 60) in
    let bounds = List.map (fun (c, inside) -> (Cell.first c, Cell.behind c, inside)) cells in
    let rec in_order = function (_, a, _) :: ((b, _, _) :: _ as rest) -> a <= b && in_order rest | _ -> true in
    check "one behind the other" (in_order bounds);
    let middles = List.map (fun ((c : Cell.t), _) -> (c.face, Cell.middle frame c, Cell.half frame c)) cells in
    for _ = 1 to 100 do
      (* most of them near the border of one of the cells *)
      let face, (u, v), half = match middles with [] -> ((List.hd (Cell.faces frame)).face, (0., 0.), 1.) | l -> List.nth l (Random.int (List.length l)) in
      let u = u +. any (1.5 *. half) and v = v +. any (1.5 *. half) in
      let key = Cell.point (cell face u v) in
      let found = List.find_opt (fun (first, behind, _) -> first <= key && key < behind) bounds in
      match (found, is_in area face u v) with
      | _ when not (is_on u && is_on v) -> ()
      | None, true -> fail "a point of the area is in no cell"
      | Some (_, _, true), false -> fail "a cell is not inside"
      | _ -> ()
    done
  done

let%test_unit "all points of an area are in its cells, on the sphere" =
  Random.init 1;
  let at face u v = Cube.from face (Globe.unit { x = u; y = v; z = 1. }) in
  covering_has_all ~frame:Cell.sphere ~area:on_sphere ~cell:(fun face u v -> Cell.of_point (at face u v)) ~is_on:(fun _ -> true) ~is_in:(fun area face u v -> Area.at_point area (at face u v) <> Outside)

let%test_unit "and on the plane" =
  Random.init 2;
  let frame = Cell.plane ~from:(-200.) ~until:200. in
  covering_has_all ~frame ~area:on_plane ~cell:(fun _ x y -> Cell.on_plane frame x y) ~is_on:(fun x -> Float.abs x < 200.) ~is_in:(fun area _ x y -> Area.at area x y <> Outside)

(* as one comes to them from the whole faces: the first one is divided, and those of its parts that are on the border wait behind all others *)
let from_above frame areas ~most =
  let sides cells = List.filter_map (fun cell -> match Cover.side frame areas cell with Outside -> None | side -> Some (cell, side = Inside)) cells in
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
let on_a_line (frame : Cell.frame) =
  let line () = let level = Random.int 12 in (float_of_int (Random.int ((1 lsl level) + 1)) /. float_of_int (1 lsl level)) +. if Random.bool () then 0. else any (10. ** -.Random.float 10.) in
  let at () = frame.from +. (frame.width *. line ()) in
  (at (), at (), frame.width *. (10. ** -.Random.float 11.))

let%test_unit "a covering that begins near an area is the one from above" =
  Random.init 7;
  let same ?(more = []) frame area =
    let areas = area :: more and most = if Random.bool () then 16 else 1 + Random.int 40 in
    let cells = Cover.cells frame areas ~most in
    check "the same cells" (cells = from_above frame areas ~most);
    let is_of (cell, inside) area = match Cover.side frame [ area ] cell with Outside -> false | Border -> not inside | Inside -> true in
    check "each is of all areas" (List.for_all (fun cell -> List.for_all (is_of cell) areas) cells)
  in
  for _ = 1 to 3000 do
    same Cell.sphere (on_sphere ());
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

let%test_unit "a covering is not much larger than what it covers" =
  Random.init 9;
  let size (cell, _) =
    let u, v = Cell.middle Cell.sphere cell and width = 2. *. Cell.half Cell.sphere cell in
    width *. width /. ((1. +. (u *. u) +. (v *. v)) ** 1.5)
  in
  (* a circle, or a ring, and how many times as large its cells may be on average *)
  let larger ~hole ~cells far most =
    let all = Globe.chord_of far and n = 300 in
    let least = hole *. all in
    let one _ =
      let covering = Cover.cells Cell.sphere [ Area.cap (point (place ())) ~least ~most:all ] ~most:cells in
      List.fold_left (fun sum cell -> sum +. size cell) 0. covering /. (Float.pi *. (all -. least))
    in
    let mean = List.fold_left ( +. ) 0. (List.init n one) /. float_of_int n in
    if mean > most then fail (Printf.sprintf "%g times as large, with %g and %d cells" mean far cells)
  in
  larger ~hole:0. ~cells:16 1e-5 2.4;
  larger ~hole:0. ~cells:16 0.5 2.7;
  larger ~hole:0. ~cells:200 0.01 1.2;
  larger ~hole:0.8 ~cells:200 0.01 2.4

let%test_unit "what is inside of a figure is so whatever else is there" =
  Random.init 8;
  for _ = 1 to 300 do
    let middle = place () and far = 10. ** (Random.float 3. -. 2.) in
    let one = Area.figure (Shape.polygon [ ring middle far 20 ]) and other = Area.figure (Line (ring middle (0.5 *. far) 5)) in
    let is_inside figures cell = Cover.side Cell.sphere [ Area.round figures ] cell = Inside in
    let cells = Cover.cells Cell.sphere [ Area.round [ one ] ] ~most:60 in
    List.iter (fun (cell, _) -> check "the same" (is_inside [ one ] cell = is_inside [ one; other ] cell)) cells
  done

let%test_unit "a circle on the sphere is found in degrees, too" =
  Random.init 3;
  let frame = Cell.plane ~from:(-180.) ~until:180. in
  for _ = 1 to 300 do
    let ((x, y) as middle) = place () and far = 10. ** (Random.float 5. -. 3.) in
    let area = Area.cap (point middle) ~least:0. ~most:(Globe.chord_of (far *. Float.pi /. 180.)) in
    let bounds = List.map (fun (c, _) -> (Cell.first c, Cell.behind c)) (Cover.cells frame [ area ] ~most:20) in
    for _ = 1 to 100 do
      let x, y = if Random.bool () then place () else near (x, y) (2. *. far) in
      let key = Cell.point (Cell.on_plane frame x y) in
      if Area.at area x y <> Outside && not (List.exists (fun (first, behind) -> first <= key && key < behind) bounds) then fail (Printf.sprintf "%g %g is not found" x y)
    done
  done

let%test_unit "what is drawn on the plane has its border, too" =
  Random.init 6;
  let number () = float_of_int (Random.int 2001 - 1000) /. 100. in
  for _ = 1 to 5000 do
    let a = number () and b = number () and c = number () and d = number () in
    let west = Float.min a b and east = Float.max a b and south = Float.min c d and north = Float.max c d in
    let area = Area.flat [| (west, south); (east, south); (east, north); (west, north) |] in
    let is_in (x, y) = if Area.at area x y = Outside then fail (Printf.sprintf "%g %g is not in %g..%g %g..%g" x y west east south north) in
    let across = (west +. east) /. 2. and up = (south +. north) /. 2. in
    if west < east && south < north then List.iter is_in [ (west, up); (east, up); (across, south); (across, north); (west, south); (east, south); (east, north); (west, north) ]
  done

(* much of a map is drawn in whole degrees: then a point is on the line of an edge, and an edge on the diagonal of a face *)
let%test_unit "a point is inside or not, whichever corner is the first" =
  Random.init 5;
  let one_of l = List.nth l (Random.int (List.length l)) in
  let on_map (x, y) = (float_of_int (if x > 180 then x - 360 else if x < -180 then x + 360 else x), float_of_int (Int.max (-90) (Int.min 90 y))) in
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
    let answers = match Area.at_point (Area.round [ Area.figure (from 0) ]) p with Border -> holds | where -> (where = Inside) :: holds in
    if List.length (List.sort_uniq Bool.compare answers) > 1 then
      fail (String.concat " " (List.map (fun (x, y) -> Printf.sprintf "[%d,%d]" x y) (at :: corners)))
  done

let%test_unit "keys of cells" =
  Random.init 4;
  for _ = 1 to 5000 do
    let deep = Cell.of_point (point (place ())) in
    let level = Random.int Cell.deepest in
    let cell = Cell.above deep level in
    let other = Cell.of_point (point (place ())) in
    let within (c : Cell.t) = c.face = cell.face && Cell.above c level = cell in
    let between key first behind = first <= key && key < behind in
    check "it is in the one above" (between (Cell.point deep) (Cell.first cell) (Cell.behind cell));
    check "and another if it is" (between (Cell.point other) (Cell.first cell) (Cell.behind cell) = within other);
    let part = Cell.above deep (level + Random.int (Cell.deepest - level)) and other = Cell.above other (Random.int Cell.deepest) in
    let inside = Random.bool () in
    check "areas too" (between (Cell.area part ~inside) (Cell.first_area cell) (Cell.behind_area cell));
    check "and no others" (between (Cell.area other ~inside) (Cell.first_area cell) (Cell.behind_area cell) = (other.level >= level && within other));
    let is_as_its_key a b = Int.compare (Cell.compare a b) 0 = Int.compare (String.compare (Cell.first a) (Cell.first b)) 0 in
    check "in the order of their keys" (is_as_its_key cell other && is_as_its_key other cell && is_as_its_key part cell && is_as_its_key part (Cell.above deep level));
    check "inside is next to it" (Cell.area part ~inside:false < Cell.area part ~inside:true);
    check "so long" (String.length (Cell.area part ~inside) = Cell.size)
  done
