open Shape

exception Yes

let some_pair a b test = match Area.pairs a b (fun k l -> if test k l then raise_notrace Yes) with () -> false | exception Yes -> true

let holds (a : Area.figure) p =
  match a.shape with
  | Polygon _ -> ( match Area.in_figure a p with Border -> Shape.holds a.shape p | where -> where = Inside)
  | shape -> Shape.holds shape p

(* ---- polygons ------------------------------------------------------------------------------------------- *)

(* how each ring of one touches each of the other *)
let touches a rings b others =
  let found = Array.make_matrix (List.length rings) (List.length others) 0 in
  Area.pairs a b (fun k l ->
      let i, ring, k = Ring.of_edge rings k and j, other, l = Ring.of_edge others l in
      found.(i).(j) <- found.(i).(j) lor Ring.touch ring k other l);
  found

(* Where a ring is in a polygon: in an odd number of its rings, or across one of them. [touches] says how the ring touches each. *)
let place a rings touches (ring : Ring.t) : Ring.place =
  if List.for_all (( = ) 0) touches then if holds a ring.points.(0) then Inside else Outside
  else
    let add (so_far : Ring.place) touches r : Ring.place =
      match (so_far, Ring.place touches r ring) with
      | Across, _ | _, Across -> Across
      | Outside, place | place, Outside -> place
      | Inside, Inside -> Outside
    in
    List.fold_left2 add Outside touches rings

let column found j = Array.to_list (Array.map (fun row -> row.(j)) found)
let row found i = List.map Ring.turned (Array.to_list found.(i))

(* ---- lines ------------------------------------------------------------------------------------------------ *)

(* The way of a line through a polygon: [see is_inside p q] for what is between two crossings, unless they are one corner. A crossing
   is how far along the edge it is, 0 or 1 in a corner that both have, and where; [cross] says it of two edges that cross. *)
let follow a rings b line ~cross see =
  let crossings = Array.make (Array.length line - 1) [] in
  Area.pairs a b (fun k l ->
      if not (List.mem_assoc k crossings.(l)) then
        let _, (ring : Ring.t), at = Ring.of_edge rings k in
        let p = line.(l) and q = line.(l + 1) and c = ring.points.(at) and d = Ring.next ring.points at in
        let add crossing = crossings.(l) <- (k, crossing) :: crossings.(l) in
        match Side.crossing p q c d with
        | 1 -> add (cross p q c d)
        | 0 when Side.turns_past p q c d -> add (if Globe.(same p c || same p d) then (0., p) else (1., q))
        | _ -> ());
  let is_inside = ref (holds a line.(0)) in
  let along l crossings =
    let until from until = (if from <> until then see !is_inside (snd from) (snd until)); until in
    let pass from crossing = let crossing = until from crossing in is_inside := not !is_inside; crossing in
    ignore (until (List.fold_left pass (0., line.(l)) (List.sort compare (List.map snd crossings))) (1., line.(l + 1)))
  in
  Array.iteri along crossings

let some_part a rings b line ~cross test =
  match follow a rings b line ~cross (fun is_inside p q -> if test is_inside p q then raise_notrace Yes) with () -> false | exception Yes -> true

(* Whether some of a line is inside, or outside. Where it crosses the border it is both, wherever rounding would put that. *)
let is_somewhere a rings b line ~inside = some_part a rings b line ~cross:(fun _ _ _ _ -> raise_notrace Yes) (fun is_inside _ _ -> is_inside = inside)

(* The same of a part that is longer than 1e-10 degrees: MongoDB overlooks a hundredth of a millimetre where a line has to be within. *)
let is_long_somewhere a rings b line ~inside =
  let cross p q c d = let x = Side.meeting p q c d in let before = Globe.angle p x in (before /. (before +. Globe.angle x q), x) in
  some_part a rings b line ~cross (fun is_inside p q -> is_inside = inside && Globe.angle p q > 1e-10 *. Float.pi /. 180.)

(* ---- one shape and another ---------------------------------------------------------------------------------- *)

let small_part (a : Area.figure) (border : Ring.t) = { a with shape = Polygon [ border ]; circle = border.circle }

let rec meet (a : Area.figure) (b : Area.figure) =
  (not (Globe.are_apart a.circle b.circle))
  &&
  match (a.shape, b.shape) with
  | Point p, Point q -> Leaf.of_point p = Leaf.of_point q
  | Point _, _ | Line _, (Polygon _ | Drawn _) | Polygon _, Drawn _ -> meet b a
  | Line l, Point p ->
    let leaf = Leaf.of_point p in
    Array.exists (Leaf.has leaf) l || meet a (Area.figure (Line (Leaf.border leaf)))
  | Line l, Line m -> some_pair a b (fun k n -> Side.crossing l.(k) l.(k + 1) m.(n) m.(n + 1) >= 0)
  | Polygon _, Point p when Area.in_figure a p <> Border -> holds a p
  | (Polygon _ | Drawn _), Point p -> meet a (Area.figure (Shape.polygon [ Leaf.(corners (of_point p)) ]))
  | Polygon rings, Line l -> is_somewhere a rings b l ~inside:true
  | Polygon rings, Polygon others ->
    let found = touches a rings b others in
    place a rings (column found 0) (List.hd others) <> Outside || place b others (row found 0) (List.hd rings) <> Outside
  | Drawn { border; is_inside }, Line l ->
    some_pair a b (fun k n -> Side.crossing border.points.(k) (Ring.next border.points k) l.(n) l.(n + 1) >= 0) || Ring.holds border l.(0) = is_inside
  | Drawn { border; is_inside }, Polygon _ -> let small = small_part a border in if is_inside then meet small b else not (within small b)
  | Drawn _, Drawn _ -> false

and within (a : Area.figure) (b : Area.figure) =
  (not (Globe.are_apart a.circle b.circle))
  &&
  match (a.shape, b.shape) with
  | _, Point p -> holds a p || meet a b
  | Drawn { border; is_inside }, Line l -> not (is_somewhere (small_part a border) [ border ] b l ~inside:(not is_inside))
  | Drawn { border; is_inside }, _ -> let small = small_part a border in if is_inside then within small b else not (meet small b)
  | Polygon rings, Line l -> is_long_somewhere a rings b l ~inside:true && not (is_long_somewhere a rings b l ~inside:false)
  | Polygon rings, Polygon others ->
    let found = touches a rings b others in
    place a rings (column found 0) (List.hd others) = Inside
    && List.for_all Fun.id (List.mapi (fun i hole -> i = 0 || place b others (row found i) hole = Outside) rings)
  | (Point _ | Line _), _ | _, Drawn _ -> false
