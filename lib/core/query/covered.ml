type t = { areas : Area.t list; cells : (Cell.t * bool) list; ranges : (Bounds.range * bool) list }

let asked (frame : Cell.frame) (c : Selector.condition) =
  let is_known : Area.t -> bool = function Cap _ -> true | Round _ -> not frame.on_plane | Box _ | Disc _ | Flat _ -> frame.on_plane in
  match c with
  | Place { area; _ } when is_known area -> Some (area, true)
  | Near centre when is_known centre.around -> Some ((Geo.reach centre).area, false)
  | _ -> None

let between first behind = Bounds.Between (first, Some behind)

(* the keys of cells that lie next to each other are one range, if both are inside or neither is *)
let rec joined : (Bounds.range * bool) list -> (Bounds.range * bool) list = function
  | (Between (lo, Some hi), inside) :: (Between (lo', hi'), as_well) :: rest when String.equal hi lo' && Bool.equal inside as_well ->
    joined ((Between (lo, hi'), inside) :: rest)
  | range :: rest -> range :: joined rest
  | [] -> []

(* What is no point is found by the cells that are in one of these, and by those that one of these is in. *)
let around cells =
  let itself (cell : Cell.t) = between (Cell.first_area cell) (Cell.behind_area cell) in
  let one cell = Bounds.Between (Cell.area cell ~inside:false, Key_codec.successor (Cell.area cell ~inside:true)) in
  (* they are in the order of their keys: what one of them is in together with any before it, it is in together with the last one *)
  let rec above last found (cell : Cell.t) =
    if cell.level = 0 then found
    else
      let whole = Cell.above cell (cell.level - 1) in
      if Cell.holds whole last then found else above last (one whole :: found) whole
  in
  let add (last, found) cell = (cell, above last found cell) in
  let on_no_face : Cell.t = { face = -1; level = 0; x = 0; y = 0 } in
  Bounds.union (List.map itself cells @ snd (List.fold_left add (on_no_face, []) cells))

(* the keys of all points come before those of what is none *)
let of_cells areas cells ~points =
  let in_cells = joined (List.map (fun (cell, inside) -> (between (Cell.first cell) (Cell.behind cell), inside)) cells) in
  { areas; cells; ranges = (in_cells @ if points then [] else List.map (fun range -> (range, false)) (around (List.map fst cells))) }

let make frame areas ~points = of_cells areas (Cover.cells frame areas ~most:16) ~points

(* A cell takes the time of some forty keys, and the border goes through as many keys as the square root of the number of cells
   leaves. That is least with so many. *)
let paying entries = int_of_float ((float_of_int entries /. 40.) ** (2. /. 3.))
let most_cells = 4096

let finer frame t ~points ~entries =
  let most = Int.min most_cells (paying entries) in
  if most <= List.length t.cells then t else of_cells t.areas (Cover.cells ~from:t.cells frame t.areas ~most) ~points

let all t = Bounds.union (List.map fst t.ranges)
