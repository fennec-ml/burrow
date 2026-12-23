type t = { areas : Area.t list; cells : (Cell.t * bool) list; inside : Bounds.t; border : Bounds.t }

(* Of several places in a document the nearest one counts, so a distance that is too short says nothing of the others. *)
let up_to : Area.t -> Area.t = function
  | Cap a -> Cap [| a.(0); a.(1); a.(2); 0.; a.(4) |]
  | Disc a -> Disc [| a.(0); a.(1); 0.; a.(3) |]
  | area -> area

let asked (frame : Cell.frame) (c : Selector.condition) =
  let is_known : Area.t -> bool = function Cap _ -> true | Round _ -> not frame.on_plane | Box _ | Disc _ | Flat _ -> frame.on_plane in
  match c with
  | Place { area; _ } when is_known area -> Some (area, true)
  | Near { around; _ } when is_known around -> Some (up_to around, false)
  | _ -> None

let between first behind = Bounds.Between (first, Some behind)

(* the keys of cells that lie next to each other are one range *)
let rec joined : Bounds.t -> Bounds.t = function
  | Between (lo, Some hi) :: Between (lo', hi') :: rest when String.equal hi lo' -> joined (Between (lo, hi') :: rest)
  | range :: rest -> range :: joined rest
  | [] -> []

(* What is no point is found by the cells that are in one of these, and by those that one of these is in. *)
let around cells =
  let itself (cell : Cell.t) = between (Cell.first_area cell) (Cell.behind_area cell) in
  let above = List.sort_uniq compare (List.concat_map (fun (cell : Cell.t) -> List.init cell.level (Cell.above cell)) cells) in
  let one cell = Bounds.Between (Cell.area cell ~inside:false, Key_codec.successor (Cell.area cell ~inside:true)) in
  Bounds.union (List.map itself cells @ List.map one above)

let of_cells areas cells ~points =
  let points_in cells = joined (List.map (fun (cell, _) -> between (Cell.first cell) (Cell.behind cell)) cells) in
  let inside, border = List.partition snd cells in
  { areas; cells; inside = points_in inside; border = (points_in border @ if points then [] else around (List.map fst cells)) }

let make frame areas ~points = of_cells areas (Cover.cells frame areas ~most:16) ~points

(* A cell takes the time of some forty keys, and the border goes through as many keys as the square root of the number of cells
   leaves. That is least with so many. *)
let paying entries = int_of_float ((float_of_int entries /. 40.) ** (2. /. 3.))
let most_cells = 4096

let finer frame t ~points ~entries =
  let most = Int.min most_cells (paying entries) in
  if most <= List.length t.cells then t else of_cells t.areas (Cover.cells ~from:t.cells frame t.areas ~most) ~points

let all t = Bounds.union (t.inside @ t.border)
